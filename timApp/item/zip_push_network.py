"""Network policy and transport for server-to-server ZIP transfers."""

import ipaddress
import json
import socket
import ssl
from datetime import datetime
from urllib.parse import urlsplit

import urllib3
from urllib3 import Timeout
from urllib3.exceptions import HTTPError
from urllib3.filepost import encode_multipart_formdata

from timApp.util.flask.requesthelper import RouteException

MAX_REMOTE_RESPONSE = 1024 * 1024
TRANSITION_NETWORKS = tuple(
    ipaddress.ip_network(network)
    for network in ("64:ff9b::/96", "64:ff9b:1::/48", "2002::/16", "2001::/32")
)


def is_public_address(address: ipaddress.IPv4Address | ipaddress.IPv6Address) -> bool:
    """Check whether an address is public under the ZIP transfer policy.

    IPv4-mapped addresses use the embedded IPv4 classification; selected IPv6
    transition ranges are not treated as public.

    :param address: Resolved IP address.
    :return: Whether the address is permitted without a network exception.
    """
    if isinstance(address, ipaddress.IPv6Address):
        mapped = address.ipv4_mapped
        if mapped is not None:
            return mapped.is_global
        if any(address in network for network in TRANSITION_NETWORKS):
            return False
    return address.is_global


def valid_import_result(result: object) -> bool:
    """Check the remote import response fields consumed by the transfer UI.

    :param result: Decoded remote JSON value.
    :return: Whether the required lists and their elements have valid types.
    """
    if not isinstance(result, dict):
        return False
    for name in (
        "created_documents",
        "updated_documents",
        "unchanged_documents",
        "created_folders",
        "marked",
    ):
        values = result.get(name)
        if not isinstance(values, list) or not all(isinstance(v, str) for v in values):
            return False
    for name in ("skipped", "partial", "rights_issues"):
        values = result.get(name)
        if not isinstance(values, list) or not all(
            isinstance(v, dict)
            and isinstance(v.get("path"), str)
            and isinstance(v.get("reason"), str)
            and ("url" not in v or isinstance(v["url"], str))
            for v in values
        ):
            return False
    # Fields that older TIM versions do not return are checked only if present.
    for name in ("deleted", "not_recreated"):
        values = result.get(name, [])
        if not isinstance(values, list) or not all(isinstance(v, str) for v in values):
            return False
    summary = result.get("summary", {})
    if not isinstance(summary, dict) or not all(
        isinstance(path, str)
        and isinstance(counts, dict)
        and all(
            isinstance(name, str) and type(count) is int
            for name, count in counts.items()
        )
        for path, counts in summary.items()
    ):
        return False
    owners = result.get("source_owners")
    return isinstance(owners, list) and all(
        isinstance(v, dict)
        and isinstance(v.get("path"), str)
        and isinstance(v.get("owners"), list)
        and all(isinstance(owner, str) for owner in v["owners"])
        for v in owners
    )


def resolve_push_target(
    url: str, allow_http: bool, allowed_networks: list[str]
) -> tuple[str, str, int, str]:
    """Validate an origin and resolve it to an address allowed by network policy.

    All resolved addresses must be public or explicitly allowed.

    :param url: Remote TIM HTTP(S) origin without a document path.
    :param allow_http: Whether unencrypted HTTP is permitted.
    :param allowed_networks: CIDR networks allowed in addition to public addresses.
    :return: Scheme, hostname, port and one validated IP address.
    :raises RouteException: If the origin, DNS result or policy is invalid.
    """
    try:
        parsed = urlsplit(url)
        hostname = parsed.hostname
        port = parsed.port
    except ValueError as e:
        raise RouteException("Invalid remote TIM address.") from e
    if (
        parsed.scheme not in ("http", "https")
        or not hostname
        or parsed.username is not None
        or parsed.password is not None
        or parsed.path not in ("", "/")
        or parsed.query
        or parsed.fragment
    ):
        raise RouteException("Remote TIM address must be an HTTP(S) origin.")
    if parsed.scheme == "http" and not allow_http:
        raise RouteException("HTTP destinations are disabled on this server.")
    try:
        hostname = hostname.encode("idna").decode("ascii")
        port = port or (443 if parsed.scheme == "https" else 80)
        networks = [ipaddress.ip_network(n, strict=False) for n in allowed_networks]
        addresses = {
            ipaddress.ip_address(sockaddr[0])
            for *_, sockaddr in socket.getaddrinfo(
                hostname, port, 0, socket.SOCK_STREAM
            )
        }
    except (OSError, ValueError, UnicodeError) as e:
        raise RouteException(
            "Cannot resolve remote TIM address or network policy."
        ) from e
    if not addresses or any(
        not is_public_address(addr)
        and not any(addr.version == net.version and addr in net for net in networks)
        for addr in addresses
    ):
        raise RouteException("Remote TIM address is not allowed by network policy.")
    address = str(sorted(addresses, key=lambda a: (a.version, int(a)))[0])
    return parsed.scheme, hostname, port, address


def send_zip_push(
    url: str,
    username: str,
    key: str,
    pin: str,
    folder: str,
    archive: bytes,
    allow_http: bool,
    allowed_networks: list[str],
    force: bool = False,
    base_time: datetime | None = None,
    source_name: str | None = None,
) -> dict:
    """Send an archive and validate the remote import result.

    :param url: Remote TIM origin.
    :param username: Remote API key owner's username.
    :param key: Full API key.
    :param pin: PIN for the key.
    :param folder: Existing remote destination folder path.
    :param archive: ZIP data to import.
    :param allow_http: Whether HTTP destinations are allowed.
    :param allowed_networks: Additional allowed destination networks.
    :param force: Make the remote folder exactly like the archive: no merge,
        and remote items missing from the archive are moved to the trash.
    :param base_time: Time on the remote TIM's clock whose document versions
        the remote TIM uses as the Base of its merge, or None.
    :param source_name: Name of the pushed folder for the remote marker texts.
    :return: Validated import result from the remote TIM.
    :raises RouteException: If the transfer or remote response is invalid.
    """
    data = transfer_zip(
        url,
        username,
        key,
        pin,
        folder,
        archive,
        allow_http,
        allowed_networks,
        force=force,
        base_time=base_time,
        source_name=source_name,
    )
    try:
        result = json.loads(data)
    except (ValueError, UnicodeDecodeError) as e:
        raise RouteException("Remote TIM returned invalid JSON.") from e
    if not valid_import_result(result):
        raise RouteException("Remote TIM returned an invalid import result.")
    return result


def pull_zip(
    url: str,
    username: str,
    key: str,
    pin: str,
    folder: str,
    allow_http: bool,
    allowed_networks: list[str],
    max_size: int,
    base_time: datetime | None = None,
) -> bytes:
    """Fetch a remote folder archive using the key owner's credentials.

    :param url: Remote TIM origin.
    :param username: Remote API key owner's username.
    :param key: Full API key.
    :param pin: PIN for the key.
    :param folder: Existing remote source folder path.
    :param allow_http: Whether HTTP destinations are allowed.
    :param allowed_networks: Additional allowed destination networks.
    :param max_size: Maximum accepted response size in bytes.
    :param base_time: Time of the last sync on the remote clock; the remote
        marks the documents unchanged since then in the ZIP metadata.
    :return: Remote ZIP data, to be validated by the importer.
    :raises RouteException: If the transfer fails or exceeds the size limit.
    """
    return transfer_zip(
        url,
        username,
        key,
        pin,
        folder,
        None,
        allow_http,
        allowed_networks,
        max_size,
        base_time=base_time,
    )


def transfer_zip(
    url: str,
    username: str,
    key: str,
    pin: str,
    folder: str,
    archive: bytes | None,
    allow_http: bool,
    allowed_networks: list[str],
    max_size: int = MAX_REMOTE_RESPONSE,
    force: bool = False,
    base_time: datetime | None = None,
    source_name: str | None = None,
) -> bytes:
    """POST a ZIP transfer request over a policy-checked, IP-pinned connection.

    Redirects are rejected and HTTPS validates the original hostname.

    :param url: Remote TIM origin.
    :param username: Remote API key owner's username.
    :param key: Full API key.
    :param pin: PIN for the key.
    :param folder: Remote folder path.
    :param archive: ZIP data for push, or None for pull.
    :param allow_http: Whether HTTP destinations are allowed.
    :param allowed_networks: Additional allowed destination networks.
    :param max_size: Maximum response size in bytes.
    :param force: Ask the remote TIM to import a pushed archive in force mode.
    :param base_time: Base time for the remote import of a pushed archive, or
        for marking unchanged documents in a pulled archive.
    :param source_name: Name of a pushed folder for the remote marker texts.
    :return: Raw response body.
    :raises RouteException: If policy, connection, status or size checks fail.
    """
    scheme, hostname, port, address = resolve_push_target(
        url, allow_http, allowed_networks
    )
    fields: dict[str, str | tuple[str, bytes, str]] = {
        "username": username,
        "key": key,
        "pin": pin,
        "folder": folder,
    }
    if archive is not None:
        fields["file"] = ("transfer.zip", archive, "application/zip")
        if force:
            fields["force"] = "true"
        if source_name:
            fields["source_name"] = source_name
    if base_time is not None:
        fields["base_time"] = base_time.isoformat()
    body, content_type = encode_multipart_formdata(fields)
    pool: urllib3.HTTPConnectionPool
    if scheme == "https":
        pool = urllib3.HTTPSConnectionPool(
            address,
            port,
            cert_reqs=ssl.CERT_REQUIRED,
            assert_hostname=hostname,
            server_hostname=hostname,
            timeout=Timeout(connect=10, read=120),
            retries=False,
        )
    else:
        pool = urllib3.HTTPConnectionPool(
            address, port, timeout=Timeout(connect=10, read=120), retries=False
        )
    host = f"[{hostname}]" if ":" in hostname else hostname
    try:
        response = pool.urlopen(
            "POST",
            "/api/zip-transfer/push"
            if archive is not None
            else "/api/zip-transfer/pull",
            body=body,
            headers={"Host": f"{host}:{port}", "Content-Type": content_type},
            redirect=False,
            preload_content=False,
        )
        try:
            data = response.read(max_size + 1)
            if len(data) > max_size:
                raise RouteException("Remote TIM response is too large.")
            if response.status != 200:
                raise RouteException(f"Remote TIM returned HTTP {response.status}.")
            return data
        finally:
            response.close()
    except HTTPError as e:
        raise RouteException("Could not connect to remote TIM.") from e
    finally:
        pool.close()
