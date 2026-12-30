"""Machine ids: each TIM instance gives global ids from its own range.

A global id is ``machine * 10^11 + number``, so every TIM instance (machine)
has its own range of 100 billion ids, and ids do not collide
when data is transferred between machines. Production is machine 0,
so its existing ids stay as they are.

The base is decimal so that people can read the machine from a raw id:
it is all but the last 11 digits, such as 100 in 10000000000073.

Temporary users have negative ids: ``-(machine * 10^11 + number)``,
where number is at least 1.

The machine is set with the setting ``TIM_MACHINE_ID``. The database remembers
it in the limits of the id sequences, and TIM refuses to start
if they do not match the setting. ``flask machine-id set`` sets the limits.
"""

from dataclasses import dataclass

from sqlalchemy import Connection, Sequence, text

from timApp.timdb.sqa import db

NUMBERS_PER_MACHINE = 10**11
"""How many ids one machine id gives in each table."""

MAX_MACHINE_ID = 2**53 // NUMBERS_PER_MACHINE - 1
"""The largest machine id (90070). With it, ids stay within 2^53, exact in
JavaScript. If more machines are needed, ids must go to JavaScript as strings."""

MAX_GLOBAL_ID = (MAX_MACHINE_ID + 1) * NUMBERS_PER_MACHINE - 1
"""The largest id that any machine gives."""

NO_MACHINE_ID = -1
"""The value of TIM_MACHINE_ID when the ids are not global yet."""

OFFICIAL_MACHINES = range(0, 100)
"""Machine ids of official TIMs, such as production. 100–199 are for the
machines of developers and 200–299 for test machines."""


def is_official(machine: int) -> bool:
    """Tell whether a machine is an official TIM, whose ids are the right ones.

    An official TIM never gives its documents the ids of another TIM.

    :param machine: The machine id.
    :return: True for machines 0–99.
    """
    return machine in OFFICIAL_MACHINES


FIRST_PRIVATE_MACHINE = 90000
"""The first machine id that anyone may use without asking, as private IP
addresses. Two such machines may have the same id, so their ids are kept only
in transfers between machines of this range."""


def is_private(machine: int) -> bool:
    """Tell whether a machine has an id that anyone may use.

    :param machine: The machine id.
    :return: True for machines 90000 and up.
    """
    return machine >= FIRST_PRIVATE_MACHINE


FULL_WARNING_SHARE = 0.9
"""Warn at startup when a sequence has used this share of its range."""

GLOBAL_ID_TABLES = [
    "annotation",
    "answer",
    "askedjson",
    "askedquestion",
    "block",
    "event",
    "eventtag",
    "internalmessage",
    "lecture",
    "useraccount",
    "usergroup",
    "velp",
    "velplabel",
    "velpversion",
    "readparagraph",
    "annotationcomment",
    "usernotes",
    "lectureanswer",
    "message",
    "answertag",
]
"""Tables whose own id is global: the rows are transferred between machines
and have no natural key. The first 14 are those of the bigint migration
7c41b0e5d9f2, the rest those of migration 9b3d5f7a1c08.

Other tables keep ids of their own machine: their rows are not transferred,
or they are transferred by a natural key (useranswer: answer and user).
The machine where a row was made is read from the nearest global id."""

TEMP_USER_TABLE = "useraccount"
"""The table of the temporary users."""

TEMP_USER_SEQUENCE_NAME = "useraccount_temp_id_seq"
"""The descending sequence of the ids of temporary users."""

temp_user_id_sequence = Sequence(
    TEMP_USER_SEQUENCE_NAME,
    start=-1,
    increment=-1,
    minvalue=-(NUMBERS_PER_MACHINE - 1),
    maxvalue=-1,
    metadata=db.metadata,
)
"""Gives the ids of temporary users. Created here in the range of machine 0,
like the migration does. ``flask machine-id set`` moves it to the machine."""


@dataclass(frozen=True)
class IdRange:
    """The ids that one machine gives in one table.

    ``first`` is the first id given and ``last`` the last one. For the negative
    ids of temporary users, ``first`` is the one nearest to zero.
    """

    first: int
    """The first id of the range."""

    last: int
    """The last id of the range."""

    @property
    def descending(self) -> bool:
        """Whether the ids are given downwards from first to last.

        :return: True for the negative range of temporary users.
        """
        return self.last < self.first

    @property
    def min_value(self) -> int:
        """The smallest id of the range, as in MINVALUE of a sequence.

        :return: The smaller of first and last.
        """
        return min(self.first, self.last)

    @property
    def max_value(self) -> int:
        """The largest id of the range, as in MAXVALUE of a sequence.

        :return: The larger of first and last.
        """
        return max(self.first, self.last)

    def contains(self, value: int) -> bool:
        """Tells whether an id is in the range.

        :param value: The id.
        :return: True if min_value <= value <= max_value.
        """
        return self.min_value <= value <= self.max_value

    def used_share(self, next_value: int) -> float:
        """Tells how much of the range is used.

        :param next_value: The next id that the sequence gives.
        :return: The used share, from 0 to 1.
        """
        return abs(next_value - self.first) / NUMBERS_PER_MACHINE


def check_machine_id(machine: int) -> None:
    """Checks that a machine id is valid.

    :param machine: The machine id.
    :raises ValueError: If the id is not between 0 and MAX_MACHINE_ID.
    """
    if not 0 <= machine <= MAX_MACHINE_ID:
        raise ValueError(
            f"Machine id must be between 0 and {MAX_MACHINE_ID}, not {machine}"
        )


def id_range(machine: int) -> IdRange:
    """Returns the range of positive global ids of a machine.

    Machine 0 starts from 1, because 0 is reserved (anonymous user,
    group "Logged-in users").

    :param machine: The machine id.
    :return: The range machine * 10^11 ... (machine + 1) * 10^11 - 1.
    :raises ValueError: If the machine id is not valid.
    """
    check_machine_id(machine)
    start = machine * NUMBERS_PER_MACHINE
    return IdRange(max(start, 1), start + NUMBERS_PER_MACHINE - 1)


def temp_user_id_range(machine: int) -> IdRange:
    """Returns the range of the negative ids of temporary users of a machine.

    :param machine: The machine id.
    :return: The range -(machine * 10^11 + 1) ... -(machine * 10^11 + 10^11 - 1).
    :raises ValueError: If the machine id is not valid.
    """
    positive = id_range(machine)
    start = machine * NUMBERS_PER_MACHINE
    return IdRange(-(start + 1), -positive.last)


def machine_of_limits(min_value: int, max_value: int) -> int | None:
    """Tells which machine the limits of a sequence belong to.

    :param min_value: MINVALUE of the sequence.
    :param max_value: MAXVALUE of the sequence.
    :return: The machine id, or None if the limits are not those of any machine.
    """
    if max_value > 0:
        machine = max_value // NUMBERS_PER_MACHINE
        expected = id_range(machine) if machine <= MAX_MACHINE_ID else None
    else:
        machine = (-min_value) // NUMBERS_PER_MACHINE
        expected = temp_user_id_range(machine) if machine <= MAX_MACHINE_ID else None
    if expected and (expected.min_value, expected.max_value) == (min_value, max_value):
        return machine
    return None


@dataclass(frozen=True)
class SequenceState:
    """The current state of the id sequence of a table."""

    table: str
    """The table whose id the sequence gives."""

    sequence: str
    """The name of the sequence, with its schema if needed."""

    min_value: int
    """MINVALUE of the sequence."""

    max_value: int
    """MAXVALUE of the sequence."""

    increment: int
    """INCREMENT BY of the sequence: 1, or -1 for temporary users."""

    last_value: int | None
    """The last id the sequence gave, or None if it has not given any."""

    column: str = "id"
    """The primary key column of the table, quoted for SQL if needed."""

    @property
    def machine(self) -> int | None:
        """The machine whose range the limits are.

        :return: The machine id, or None if the sequence is not limited to a machine.
        """
        return machine_of_limits(self.min_value, self.max_value)

    def expected_range(self, machine: int) -> IdRange:
        """Returns the range that the sequence should have on a machine.

        :param machine: The machine id.
        :return: The range of positive ids, or of temporary users for a descending sequence.
        """
        if self.increment < 0:
            return temp_user_id_range(machine)
        return id_range(machine)


SEQUENCE_STATES = text(
    """
SELECT t.name AS table_name, quote_ident(a.attname) AS column_name,
       s.oid::regclass::text AS sequence,
       q.seqmin AS min_value, q.seqmax AS max_value, q.seqincrement AS increment,
       pg_sequence_last_value(s.oid) AS last_value
FROM unnest(CAST(:tables AS text[]), CAST(:sequences AS text[])) AS t(name, seq)
JOIN pg_index i ON i.indrelid = to_regclass(t.name) AND i.indisprimary
JOIN pg_attribute a ON a.attrelid = i.indrelid AND a.attnum = i.indkey[0]
JOIN pg_class s
  ON s.oid = to_regclass(coalesce(t.seq, pg_get_serial_sequence(t.name, a.attname)))
JOIN pg_sequence q ON q.seqrelid = s.oid
ORDER BY 1, 2
"""
)


def sequence_states(
    conn: Connection,
    tables: list[str] | None = None,
    temp_user_table: str | None = TEMP_USER_TABLE,
    temp_user_sequence: str | None = TEMP_USER_SEQUENCE_NAME,
) -> list[SequenceState]:
    """Reads the id sequences of the global tables.

    Tables without an id sequence are skipped.

    :param conn: The database connection.
    :param tables: The tables whose id sequences are read. Default: GLOBAL_ID_TABLES.
    :param temp_user_table: The table of temporary users, or None to skip them.
    :param temp_user_sequence: The sequence of temporary users.
    :return: The sequences, ordered by table.
    """
    names = list(GLOBAL_ID_TABLES if tables is None else tables)
    sequences: list[str | None] = [None] * len(names)
    if temp_user_table and temp_user_sequence:
        names.append(temp_user_table)
        sequences.append(temp_user_sequence)
    rows = conn.execute(SEQUENCE_STATES, {"tables": names, "sequences": sequences})
    return [
        SequenceState(
            r.table_name,
            r.sequence,
            r.min_value,
            r.max_value,
            r.increment,
            r.last_value,
            r.column_name,
        )
        for r in rows
    ]


def sequence_problems(states: list[SequenceState], machine: int) -> list[str]:
    """Checks that the sequences agree with the machine id setting.

    With a machine id, every sequence must have the limits of that machine.
    Without one (NO_MACHINE_ID), no sequence may be limited to another machine than 0,
    because then the database belongs to that machine.

    :param states: The sequences, from sequence_states.
    :param machine: The setting TIM_MACHINE_ID.
    :return: One message for each sequence that is wrong. Empty if all are right.
    """
    problems = []
    for s in states:
        if machine == NO_MACHINE_ID:
            if s.machine not in (None, 0):
                problems.append(
                    f"{s.sequence} is limited to machine {s.machine}, "
                    f"but TIM_MACHINE_ID is {NO_MACHINE_ID}"
                )
            continue
        expected = s.expected_range(machine)
        if s.machine != machine:
            problems.append(
                f"{s.sequence} has the range {s.min_value} ... {s.max_value}, "
                f"but machine {machine} has {expected.min_value} ... {expected.max_value}"
            )
        elif s.last_value is not None and not expected.contains(s.last_value):
            problems.append(
                f"{s.sequence} is at {s.last_value}, outside the range of machine {machine}"
            )
    return problems


def sequence_warnings(states: list[SequenceState]) -> list[str]:
    """Warns about sequences whose machine range is nearly full.

    :param states: The sequences, from sequence_states.
    :return: One message for each sequence that has used FULL_WARNING_SHARE of its range.
    """
    warnings = []
    for s in states:
        machine = s.machine
        if machine is None or s.last_value is None:
            continue
        share = s.expected_range(machine).used_share(s.last_value)
        if share >= FULL_WARNING_SHARE:
            warnings.append(
                f"{s.sequence} has used {share:.0%} of the range of machine {machine}. "
                f"Give the machine an extra machine id for this table."
            )
    return warnings


@dataclass(frozen=True)
class SequenceChange:
    """A planned change of one sequence by set_machine_sequences."""

    state: SequenceState
    """The sequence before the change."""

    new_range: IdRange
    """The range of the machine."""

    next_value: int
    """The next id that the sequence gives after the change."""

    @property
    def changes_anything(self) -> bool:
        """Whether the change differs from the current state.

        :return: False if the limits are already right and the sequence continues as it is.
        """
        r = self.new_range
        s = self.state
        current_next = (
            None if s.last_value is None else s.last_value + (-1 if r.descending else 1)
        )
        return (s.min_value, s.max_value) != (r.min_value, r.max_value) or (
            current_next is not None and current_next != self.next_value
        )


def plan_machine_sequences(
    conn: Connection, machine: int, states: list[SequenceState]
) -> list[SequenceChange]:
    """Plans moving the sequences to the range of a machine.

    A sequence never gives an id that is already used in the range:
    it continues after the largest id of the range (smallest for temporary users)
    and never goes back from where it is now. So setting machine 0
    on a copy of production keeps the sequences as they are.

    :param conn: The database connection.
    :param machine: The machine id.
    :param states: The sequences, from sequence_states.
    :return: The planned changes, one for each sequence.
    :raises ValueError: If the machine id is not valid or a range is full.
    """
    changes = []
    for s in states:
        r = s.expected_range(machine)
        candidates = [r.first]
        if r.descending:
            used = conn.execute(
                text(
                    f"SELECT min({s.column}) FROM {s.table} "
                    f"WHERE {s.column} BETWEEN :lo AND :hi"
                ),
                {"lo": r.min_value, "hi": r.max_value},
            ).scalar()
            if used is not None:
                candidates.append(used - 1)
            if s.last_value is not None and r.contains(s.last_value):
                candidates.append(s.last_value - 1)
            next_value = min(candidates)
        else:
            used = conn.execute(
                text(
                    f"SELECT max({s.column}) FROM {s.table} "
                    f"WHERE {s.column} BETWEEN :lo AND :hi"
                ),
                {"lo": r.min_value, "hi": r.max_value},
            ).scalar()
            if used is not None:
                candidates.append(used + 1)
            if s.last_value is not None and r.contains(s.last_value):
                candidates.append(s.last_value + 1)
            next_value = max(candidates)
        if not r.contains(next_value):
            raise ValueError(f"The range of machine {machine} is full in {s.sequence}")
        changes.append(SequenceChange(s, r, next_value))
    return changes


def apply_sequence_changes(conn: Connection, changes: list[SequenceChange]) -> None:
    """Sets the limits and the next values of the sequences.

    The caller commits the transaction.

    :param conn: The database connection.
    :param changes: The changes, from plan_machine_sequences.
    """
    for c in changes:
        r = c.new_range
        conn.exec_driver_sql(
            f"ALTER SEQUENCE {c.state.sequence} AS bigint "
            f"INCREMENT BY {-1 if r.descending else 1} "
            f"MINVALUE {r.min_value} MAXVALUE {r.max_value} NO CYCLE "
            f"START WITH {r.first} RESTART WITH {c.next_value}"
        )
