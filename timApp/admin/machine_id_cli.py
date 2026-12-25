"""Commands for the machine id of this TIM: ``flask machine-id show`` and ``flask machine-id set``.

Run them with ``./tim run tim flask machine-id ...``.
"""

import click
from flask.cli import AppGroup

from timApp.tim_app import app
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
from timApp.timdb.sqa import db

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
