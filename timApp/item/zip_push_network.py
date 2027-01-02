"""Network policy and transport for server-to-server ZIP transfers."""

import base64
import ipaddress
import json
import socket
import ssl
from collections.abc import Iterable, Iterator
from dataclasses import dataclass
from datetime import datetime
from io import BytesIO
from types import TracebackType
from typing import IO, Any
from urllib.parse import urlencode, urlsplit

import urllib3
from urllib3 import Timeout
from urllib3.exceptions import HTTPError, ReadTimeoutError
from urllib3.filepost import choose_boundary, encode_multipart_formdata

from timApp.util.flask.requesthelper import RouteException

try:
    from flask_babel import gettext as _
except ImportError:  # pragma: no cover
    from gettext import gettext as _

MAX_REMOTE_RESPONSE = 1024 * 1024
# The answer has the path of each known file.
MAX_FILES_RESPONSE = 16 * 1024 * 1024
# Bodies are sent and received in parts of this size. The time limit of sending
# is for each part, so a part must be small enough for a slow connection.
CHUNK_SIZE = 64 * 1024
# Of a refused request, only the start of the body is read for the reason.
MAX_ERROR_BODY = 64 * 1024
# A longer reason is shortened, so that the message stays readable.
MAX_ERROR_TEXT = 4000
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


def remote_error(response: Any) -> str | None:
    """Read the reason that the other TIM gave for refusing a request.

    TIM tells the reason as JSON ``{"error": "..."}``. Only the start of the
    body is read, so that a big error page cannot fill the memory.

    :param response: The response of the other TIM, not read yet.
    :return: The reason, shortened to MAX_ERROR_TEXT characters, or None if
        the body is not such JSON.
    """
    try:
        body = response.read(MAX_ERROR_BODY)
        error = json.loads(body).get("error")
    except (HTTPError, OSError, ValueError, AttributeError):
        return None
    if not isinstance(error, str) or not error.strip():
        return None
    error = error.strip()
    if len(error) > MAX_ERROR_TEXT:
        error = error[:MAX_ERROR_TEXT] + "…"
    return error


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
        "deleted",
        "not_recreated",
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


@dataclass
class RemoteFiles:
    """What a remote TIM answers when asked which files it has.

    The sizes are None if the remote TIM has no such limit or does not tell.
    """

    known: set[str]
    max_request_size: int | None
    max_unpacked_size: int | None
    max_file_size: int | None
    max_upload_size: int | None
    documents: int | None = None
    """How many documents the remote folder has; None if an older TIM does not
    tell."""


def file_chunks(file: IO[bytes]) -> Iterator[bytes]:
    """Read a file in parts, from its current position to the end.

    :param file: File to read.
    :return: The content in parts of at most CHUNK_SIZE bytes.
    """
    while chunk := file.read(CHUNK_SIZE):
        yield chunk


def multipart_body(
    fields: dict[str, str], file: IO[bytes] | None = None
) -> tuple[Iterable[bytes], int, str]:
    """Encode a form so that its file is read only when it is sent.

    :param fields: Text fields of the form.
    :param file: Seekable file for the field "file", sent whole, or None.
    :return: The body in parts, its size and its content type.
    """
    boundary = choose_boundary()
    if file is None:
        body, content_type = encode_multipart_formdata(fields, boundary)
        return [body], len(body), content_type
    # The form with an empty file, to be cut where the content goes.
    body, content_type = encode_multipart_formdata(
        {**fields, "file": ("transfer.zip", b"", "application/zip")}, boundary
    )
    end = f"\r\n--{boundary}--\r\n".encode()
    start = body.removesuffix(end)
    size = file.seek(0, 2)
    file.seek(0)

    def parts(content: IO[bytes]) -> Iterator[bytes]:
        """Give the form with the content of the file in its place.

        :param content: The file, positioned at its beginning.
        :return: The body in parts.
        """
        yield start
        yield from file_chunks(content)
        yield end

    return parts(file), len(body) + size, content_type


class RemoteTim:
    """A folder of another TIM, used with the API key of a user there.

    The address is checked against the network policy once, at the first
    request, and every request goes to the checked IP address. Redirects are
    rejected and HTTPS validates the original hostname. ZIPs are sent from
    and received to files in parts, so they need not fit in memory.
    """

    def __init__(
        self,
        url: str,
        username: str,
        key: str,
        pin: str,
        folder: str,
        allow_http: bool,
        allowed_networks: list[str],
        read_timeout: float = 500,
    ) -> None:
        """Keep what the requests need; nothing is sent yet.

        :param url: Remote TIM origin.
        :param username: Remote API key owner's username.
        :param key: Full API key.
        :param pin: PIN for the key.
        :param folder: Existing folder path in the remote TIM.
        :param allow_http: Whether HTTP destinations are allowed.
        :param allowed_networks: Additional allowed destination networks.
        :param read_timeout: Seconds to wait for an answer; an import of a
            big folder without a base may take minutes.
        """
        self.url = url
        self.username = username
        self.key = key
        self.pin = pin
        self.folder = folder
        self.allow_http = allow_http
        self.allowed_networks = allowed_networks
        self.read_timeout = read_timeout
        self._connection: tuple[urllib3.HTTPConnectionPool, str] | None = None

    def __enter__(self) -> "RemoteTim":
        """Start to use the remote TIM; it is connected at the first request.

        :return: This object.
        """
        return self

    def __exit__(
        self,
        exc_type: type[BaseException] | None,
        exc: BaseException | None,
        traceback: TracebackType | None,
    ) -> None:
        """Close the connections; a later request checks the address again.

        :param exc_type: Type of the exception that ended the use, or None.
        :param exc: The exception, or None.
        :param traceback: Traceback of the exception, or None.
        """
        connection = self._connection
        if connection is not None:
            connection[0].close()
            self._connection = None

    def _connect(self) -> tuple[urllib3.HTTPConnectionPool, str]:
        """Check the address, if it is not checked yet, and make its pool.

        :return: The connection pool of the checked IP address, and the Host
            header with the original hostname.
        :raises RouteException: If the address is invalid or not allowed.
        """
        connection = self._connection
        if connection is not None:
            return connection
        scheme, hostname, port, address = resolve_push_target(
            self.url, self.allow_http, self.allowed_networks
        )
        timeout = Timeout(connect=10, read=self.read_timeout)
        pool: urllib3.HTTPConnectionPool
        if scheme == "https":
            pool = urllib3.HTTPSConnectionPool(
                address,
                port,
                cert_reqs=ssl.CERT_REQUIRED,
                assert_hostname=hostname,
                server_hostname=hostname,
                timeout=timeout,
                retries=False,
            )
        else:
            pool = urllib3.HTTPConnectionPool(
                address, port, timeout=timeout, retries=False
            )
        host = f"[{hostname}]" if ":" in hostname else hostname
        connection = (pool, f"{host}:{port}")
        self._connection = connection
        return connection

    def _post(
        self,
        path: str,
        body: Iterable[bytes],
        size: int,
        content_type: str,
        sink: IO[bytes],
        max_size: int,
        headers: dict[str, str] | None = None,
    ) -> None:
        """POST a body in parts and write the response to a file in parts.

        :param path: Path of the request.
        :param body: The body in parts.
        :param size: Size of the whole body.
        :param content_type: Content type of the body.
        :param sink: File to which the response is written.
        :param max_size: Maximum response size in bytes.
        :param headers: More request headers.
        :raises RouteException: If policy, connection, status or size checks fail.
        """
        pool, host = self._connect()
        try:
            response = pool.urlopen(
                "POST",
                path,
                body=body,
                headers={
                    "Host": host,
                    "Content-Type": content_type,
                    "Content-Length": str(size),
                    **(headers or {}),
                },
                redirect=False,
                preload_content=False,
            )
            try:
                if response.status != 200:
                    reason = remote_error(response)
                    if reason is None:
                        raise RouteException(
                            _("Remote TIM returned HTTP %(status)s.")
                            % {"status": response.status}
                        )
                    raise RouteException(
                        _("Remote TIM returned HTTP %(status)s: %(reason)s")
                        % {"status": response.status, "reason": reason}
                    )
                received = 0
                while chunk := response.read(CHUNK_SIZE):
                    received += len(chunk)
                    if received > max_size:
                        raise RouteException(_("Remote TIM response is too large."))
                    sink.write(chunk)
            finally:
                response.close()
        except ReadTimeoutError as e:
            raise RouteException(
                _(
                    "Remote TIM did not answer in %(seconds)s seconds. It may "
                    "still finish the transfer; sync again later."
                )
                % {"seconds": round(self.read_timeout)}
            ) from e
        except HTTPError as e:
            raise RouteException(_("Could not connect to remote TIM.")) from e

    def _post_form(
        self,
        path: str,
        fields: dict[str, str],
        sink: IO[bytes],
        max_size: int,
        file: IO[bytes] | None = None,
    ) -> None:
        """POST a form with the credentials and the folder; see _post.

        :param path: Path of the request.
        :param fields: More text fields.
        :param sink: File to which the response is written.
        :param max_size: Maximum response size in bytes.
        :param file: File to send, or None.
        """
        body, size, content_type = multipart_body(
            {
                "username": self.username,
                "key": self.key,
                "pin": self.pin,
                "folder": self.folder,
                **fields,
            },
            file,
        )
        self._post(path, body, size, content_type, sink, max_size)

    @staticmethod
    def _json(answer: BytesIO) -> Any:
        """Parse a JSON response.

        :param answer: The response.
        :return: The decoded value.
        :raises RouteException: If the response is not JSON.
        """
        try:
            return json.loads(answer.getvalue())
        except (ValueError, UnicodeDecodeError) as e:
            raise RouteException("Remote TIM returned invalid JSON.") from e

    def ask_files(self, files: str) -> RemoteFiles:
        """Ask which files the remote folder has already, and the limits there.

        :param files: Manifest of the files to push, as JSON.
        :return: The answer.
        :raises RouteException: If the request fails or the answer is invalid.
        """
        answer = BytesIO()
        self._post_form(
            "/api/zip-transfer/files", {"files": files}, answer, MAX_FILES_RESPONSE
        )
        result = self._json(answer)
        known = result.get("known") if isinstance(result, dict) else None
        if not isinstance(known, list) or not all(isinstance(p, str) for p in known):
            raise RouteException("Remote TIM returned an invalid list of files.")

        def limit(name: str) -> int | None:
            """Read a size limit from the answer.

            :param name: Name of the limit.
            :return: The limit, or None if it is missing or not positive.
            """
            value = result.get(name)
            return value if type(value) is int and value > 0 else None

        documents = result.get("documents")
        return RemoteFiles(
            set(known),
            limit("max_request_size"),
            limit("max_unpacked_size"),
            limit("max_file_size"),
            limit("max_upload_size"),
            documents if type(documents) is int and documents >= 0 else None,
        )

    def upload_file(
        self,
        path: str,
        sha1: str,
        size: int,
        content: IO[bytes],
        documents: list[str],
        file_id: int | None,
    ) -> dict[str, list[dict[str, str]]]:
        """Send one file that did not go in the ZIP of a push.

        :param path: Path of the file relative to the folder.
        :param sha1: SHA-1 of the file.
        :param size: Size of the file.
        :param content: The file, positioned at its beginning.
        :param documents: The documents that the file belongs to.
        :param file_id: The id of the file, if it is global.
        :return: attached, unchanged and skipped as in an import result.
        :raises RouteException: If the transfer or remote response is invalid.
        """
        query = {"folder": self.folder, "path": path, "sha1": sha1}
        if file_id is not None or len(documents) > 1:
            query["documents"] = json.dumps(documents)
        if file_id is not None:
            query["id"] = str(file_id)
        credentials = json.dumps(
            {"username": self.username, "key": self.key, "pin": self.pin}
        )
        answer = BytesIO()
        self._post(
            f"/api/zip-transfer/upload?{urlencode(query)}",
            file_chunks(content),
            size,
            "application/octet-stream",
            answer,
            MAX_REMOTE_RESPONSE,
            {
                "Authorization": "TimTransfer "
                + base64.b64encode(credentials.encode()).decode()
            },
        )
        result = self._json(answer)
        lists: dict[str, list[dict[str, str]]] = {}
        for name, other in (
            ("attached", "document"),
            ("unchanged", "document"),
            ("skipped", "reason"),
        ):
            items = result.get(name) if isinstance(result, dict) else None
            if not isinstance(items, list) or not all(
                isinstance(item, dict)
                and isinstance(item.get("path"), str)
                and isinstance(item.get(other), str)
                for item in items
            ):
                raise RouteException("Remote TIM returned an invalid upload result.")
            lists[name] = items
        return lists

    def push(
        self,
        archive: IO[bytes],
        force: bool = False,
        base_time: datetime | None = None,
        source_name: str | None = None,
        allow_deletions: bool = False,
        adopt: bool = False,
    ) -> dict:
        """Send an archive and validate the remote import result.

        :param archive: Seekable ZIP to import; sent whole.
        :param force: Make the remote folder exactly like the archive: no
            merge, and remote items missing from the archive are moved to
            the trash.
        :param base_time: Time on the remote TIM's clock whose document
            versions the remote TIM uses as the Base of its merge, or None.
        :param source_name: Name of the pushed folder for the remote marker
            texts.
        :param allow_deletions: Let the remote TIM delete also when the push
            would move a large part of its folder to the trash.
        :param adopt: Let the remote TIM give its documents the ids of the
            archive at the same paths (see zip_adopt).
        :return: Validated import result from the remote TIM.
        :raises RouteException: If the transfer or remote response is invalid.
        """
        fields: dict[str, str] = {}
        if force:
            fields["force"] = "true"
        if source_name:
            fields["source_name"] = source_name
        if allow_deletions:
            fields["allow_deletions"] = "true"
        if adopt:
            fields["adopt"] = "true"
        if base_time is not None:
            fields["base_time"] = base_time.isoformat()
        answer = BytesIO()
        self._post_form(
            "/api/zip-transfer/push", fields, answer, MAX_REMOTE_RESPONSE, archive
        )
        result = self._json(answer)
        if not valid_import_result(result):
            raise RouteException("Remote TIM returned an invalid import result.")
        return result

    def pull(
        self,
        sink: IO[bytes],
        max_size: int,
        max_unpacked_size: int,
        files: str,
        base_time: datetime | None = None,
    ) -> None:
        """Fetch the archive of the remote folder, to be validated by the importer.

        :param sink: File to which the ZIP is written.
        :param max_size: Size of the ZIP that the remote fills with files at
            most; the other files are listed in the metadata of the ZIP and
            can be fetched with fetch_file.
        :param max_unpacked_size: The same for the content unpacked. The
            documents are always in the ZIP, so a ZIP is accepted up to this.
        :param files: Manifest of the local files, as JSON; the remote lists
            the files that are the same there and leaves them out.
        :param base_time: Time of the last sync on the remote clock; the
            remote marks the documents unchanged since then in the ZIP
            metadata.
        :raises RouteException: If the transfer fails or exceeds the size limit.
        """
        fields = {
            "max_size": str(max_size),
            "max_unpacked_size": str(max_unpacked_size),
            "files": files,
            "list_known": "true",
        }
        if base_time is not None:
            fields["base_time"] = base_time.isoformat()
        self._post_form("/api/zip-transfer/pull", fields, sink, max_unpacked_size)

    def fetch_file(self, file_id: int, sink: IO[bytes], size: int) -> None:
        """Fetch one file that a pull left out for its size.

        :param file_id: The id of the upload in the remote TIM.
        :param sink: File to which the content is written.
        :param size: Size of the file according to the pull.
        :raises RouteException: If the transfer fails or the size differs.
        """
        start = sink.tell()
        self._post_form("/api/zip-transfer/file", {"id": str(file_id)}, sink, size)
        if sink.tell() - start != size:
            raise RouteException(_("The file was not received whole."))
