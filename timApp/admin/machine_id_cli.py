"""Commands for the machine id of this TIM: ``flask machine-id show``, ``set``,
``convert`` and ``give-ids``.

Run them with ``./tim run flask machine-id ...``.
"""

import click
from flask.cli import AppGroup

from timApp.document.caching import rclient
from timApp.tim_app import app
from timApp.timdb.dbaccess import get_files_path
from timApp.timdb.give_ids import IdGiver, describe_given_ids
from timApp.timdb.machine_id import (
    NO_MACHINE_ID,
    SequenceChange,
    SequenceState,
    apply_sequence_changes,
    check_machine_id,
    plan_machine_sequences,
    sequence_problems,
    sequence_states,
)
from timApp.timdb.machine_id_convert import (
    ConversionError,
    Converter,
    KeepGroup,
    KeepUser,
    check_no_other_connections,
    describe,
)
from timApp.timdb.sqa import db
from timApp.util.utils import cache_folder_path

machine_id_cli = AppGroup("machine-id")


def describe_state(s: SequenceState) -> str:
    """Describes one sequence on one line.

    :param s: The sequence.
    :return: Its name, limits, machine and last value.
    """
    machine = "no machine" if s.machine is None else f"machine {s.machine}"
    return (
        f"{s.sequence}: {s.min_value} ... {s.max_value} ({machine}), "
        f"last {s.last_value}"
    )


def describe_change(c: SequenceChange) -> str:
    """Describes one planned change on one line.

    :param c: The change.
    :return: The sequence with its new limits and next value.
    """
    r = c.new_range
    return (
        f"{c.state.sequence}: {r.min_value} ... {r.max_value}, next {c.next_value} "
        f"(was {c.state.min_value} ... {c.state.max_value}, last {c.state.last_value})"
    )


@machine_id_cli.command()
def show() -> None:
    """Shows TIM_MACHINE_ID and the id sequences of the global tables."""
    machine = app.config["TIM_MACHINE_ID"]
    click.echo(f"TIM_MACHINE_ID = {machine}")
    states = sequence_states(db.session.connection())
    for s in states:
        click.echo(describe_state(s))
    problems = sequence_problems(states, machine)
    for p in problems:
        click.echo(f"Problem: {p}")
    if not problems:
        click.echo("The sequences agree with TIM_MACHINE_ID.")


@machine_id_cli.command("set")
@click.option("--yes", is_flag=True, help="Do not ask for confirmation.")
def set_(yes: bool) -> None:
    """Moves the id sequences to the range of TIM_MACHINE_ID.

    Each sequence continues after the ids already used in the range,
    and never goes back from where it is.

    :param yes: Whether to skip the confirmation.
    :raises click.ClickException: If TIM_MACHINE_ID is not set or not valid,
        or a range is full.
    """
    machine = app.config["TIM_MACHINE_ID"]
    if machine == NO_MACHINE_ID:
        raise click.ClickException(
            "TIM_MACHINE_ID is not set. Set it in the TIM settings first."
        )
    try:
        check_machine_id(machine)
        conn = db.session.connection()
        changes = plan_machine_sequences(conn, machine, sequence_states(conn))
    except ValueError as e:
        raise click.ClickException(str(e))
    to_change = [c for c in changes if c.changes_anything]
    if not to_change:
        click.echo(f"The sequences are already in the range of machine {machine}.")
        return
    click.echo(f"Moving {len(to_change)} sequences to machine {machine}:")
    for c in to_change:
        click.echo(describe_change(c))
    if not yes and not click.confirm("Continue?"):
        db.session.rollback()
        click.echo("Nothing was changed.")
        return
    apply_sequence_changes(conn, to_change)
    db.session.commit()
    click.echo("Done.")


def restore_converted_files(converter: Converter) -> None:
    """Undoes the file changes of a failed conversion and tells how it went.

    :param converter: The converter that failed.
    """
    try:
        converter.restore_files()
    except OSError as e:
        click.echo(
            f"The conversion failed and the files could not be put back: {e}. "
            "The database was not changed. Restore the files from the backup."
        )
        return
    click.echo("The conversion failed; the database and the files are as before.")


@machine_id_cli.command()
@click.argument("machine", type=int)
@click.option("--dry-run", is_flag=True, help="Only show what would change.")
@click.option("--yes", is_flag=True, help="Do not ask for confirmation.")
@click.option(
    "--allow-connections",
    is_flag=True,
    help="Convert even if other programs are connected to the database.",
)
@click.option(
    "--user",
    "users",
    multiple=True,
    metavar="NAME=USER_ID:GROUP_ID",
    help="Give this user and its personal group these ids, such as your own ids "
    "in production, so that documents keep the same owner. Can be repeated.",
)
@click.option(
    "--group",
    "groups",
    multiple=True,
    metavar="NAME=GROUP_ID",
    help="Give this group this id, such as the id in production of a group that "
    "the installation created (Administrators). Can be repeated.",
)
def convert(
    machine: int,
    dry_run: bool,
    yes: bool,
    allow_connections: bool,
    users: tuple[str, ...],
    groups: tuple[str, ...],
) -> None:
    """Moves all ids of this TIM from the range of machine 0 to MACHINE.

    For a TIM that was created on its own, such as a developer's machine.
    Stop TIM first, and take a backup of the database and the files.
    Afterwards set [tim] machine_id = MACHINE in tim.conf and start TIM.

    :param machine: The machine to convert to.
    :param dry_run: Whether to only show what would change.
    :param yes: Whether to skip the confirmation.
    :param allow_connections: Whether to convert even if others use the database.
    :param users: Users who get given ids, as name=user_id:group_id.
    :param groups: Groups that get given ids, as name=group_id.
    :raises click.ClickException: If the conversion cannot be done.
    """
    if app.config["TIM_MACHINE_ID"] != NO_MACHINE_ID:
        raise click.ClickException(
            f"TIM_MACHINE_ID is already {app.config['TIM_MACHINE_ID']}; "
            "only a TIM without a machine id can be converted."
        )
    if not dry_run and not yes:
        click.echo(
            "This changes the ids of the whole database and the files of this TIM.\n"
            "Take a backup first: ./tim pg backup <folder>, and copy the files folder."
        )
        if not click.confirm(f"Convert this TIM to machine {machine}?"):
            click.echo("Nothing was changed.")
            return
    conn = db.session.connection()
    converter = None
    try:
        keep_users = [KeepUser.parse(u) for u in users]
        keep_groups = [KeepGroup.parse(g) for g in groups]
        converter = Converter(
            conn,
            machine,
            get_files_path(),
            None if dry_run else cache_folder_path,
            None if dry_run else rclient.flushdb,
            keep_users,
            keep_groups,
        )
        converter.check_preconditions(allow_connections)
        report = converter.run(dry_run)
        if dry_run:
            db.session.rollback()
        else:
            db.session.commit()
    except BaseException as e:
        db.session.rollback()
        if converter is not None:
            restore_converted_files(converter)
        if isinstance(e, ConversionError):
            raise click.ClickException(str(e))
        raise
    for line in describe(report, dry_run):
        click.echo(line)
    if dry_run:
        click.echo("Dry run: nothing was changed.")
        return
    click.echo(
        f"Done. Now set machine_id = {machine} in the [tim] section of tim.conf "
        "and start TIM (./tim up)."
    )


@machine_id_cli.command("give-ids")
@click.option("--dry-run", is_flag=True, help="Only show what would change.")
@click.option("--yes", is_flag=True, help="Do not ask for confirmation.")
@click.option(
    "--user",
    "users",
    multiple=True,
    metavar="NAME=USER_ID:GROUP_ID",
    help="Give this user and its personal group these ids, such as the ids "
    "in production. Can be repeated.",
)
@click.option(
    "--group",
    "groups",
    multiple=True,
    metavar="NAME=GROUP_ID",
    help="Give this group this id, such as the id in production. Can be repeated.",
)
def give_ids(
    dry_run: bool, yes: bool, users: tuple[str, ...], groups: tuple[str, ...]
) -> None:
    """Gives users and groups here the ids that they have in production.

    For a TIM that has been converted to its own machine range already.
    The users must exist here with the same name. Stop TIM first, and take
    a backup of the database and the files. --dry-run works while TIM is running.

    :param dry_run: Whether to only show what would change.
    :param yes: Whether to skip the confirmation.
    :param users: The users, as name=user_id:group_id.
    :param groups: The groups, as name=group_id.
    :raises click.ClickException: If the ids cannot be given.
    """
    conn = db.session.connection()
    try:
        giver = IdGiver(
            conn,
            app.config["TIM_MACHINE_ID"],
            get_files_path(),
            [KeepUser.parse(u) for u in users],
            [KeepGroup.parse(g) for g in groups],
        )
        if not dry_run:
            check_no_other_connections(conn)
            if not yes and not click.confirm(
                "Take a backup of the database and the files first. Change the ids?"
            ):
                db.session.rollback()
                click.echo("Nothing was changed.")
                return
        report = giver.run(dry_run)
    except ConversionError as e:
        db.session.rollback()
        raise click.ClickException(str(e))
    if dry_run:
        db.session.rollback()
    else:
        try:
            db.session.commit()
        except BaseException:
            giver.restore_files()
            raise
    for line in describe_given_ids(report, dry_run):
        click.echo(line)
    if dry_run:
        click.echo("Dry run: nothing was changed.")
    elif report.given:
        rclient.flushdb()
        click.echo("Done. Start TIM (./tim up). These users must log in again.")
