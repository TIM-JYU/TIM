from datetime import timezone
from enum import Enum

import dateutil
import dateutil.parser

from timApp.document.version import Version
from timApp.timdb.sqa import db
from timApp.user.usergroup import UserGroup


SAME_SAVE_SECONDS = 3
"""The changes of one save are at most this far from each other."""


class OperationType(Enum):
    Add = "Added"
    Delete = "Deleted"
    Insert = "Inserted"
    Modify = "Modified"
    Restore = "Restored"


class Operation:
    def __init__(self, op: OperationType) -> None:
        self.op = op

    @staticmethod
    def from_type_dict(op: OperationType, d: dict) -> "Operation":
        if op == OperationType.Add:
            return AddOperation(op)
        elif op == OperationType.Delete:
            return DeleteOperation(op)
        elif op == OperationType.Insert:
            return InsertOperation(op, d.get("before_id"), d.get("after_id"))
        elif op == OperationType.Modify:
            return ModifyOperation(op, old_hash=d["old_hash"], new_hash=d["new_hash"])
        elif op == OperationType.Restore:
            return RestoreOperation(op, d["ver"])
        else:
            assert False, "Unknown OperationType"

    def to_json(self):
        return None


class ModifyOperation(Operation):
    def to_json(self):
        return {"old_hash": self.old_hash, "new_hash": self.new_hash}

    def __init__(self, op: OperationType, old_hash: str, new_hash: str) -> None:
        super().__init__(op)
        self.old_hash = old_hash
        self.new_hash = new_hash

    @property
    def is_same_text(self) -> bool:
        """
        Check whether the text stayed the same.

        There are such changes at least from the time when the way of computing the
        hashes was changed.

        :return: Whether the text is the same before and after the change.
        """
        return self.old_hash == self.new_hash


class DeleteOperation(Operation):
    def __init__(self, op: OperationType) -> None:
        super().__init__(op)


class AddOperation(Operation):
    def __init__(self, op: OperationType) -> None:
        super().__init__(op)


class InsertOperation(Operation):
    def to_json(self):
        if self.after_id is not None:
            return {"before_id": self.before_id, "after_id": self.after_id}
        return {"before_id": self.before_id}

    def __init__(
        self, op: OperationType, before_id: str | None, after_id: str | None = None
    ) -> None:
        """Create an insert operation.

        :param op: Operation type.
        :param before_id: ID of the paragraph the new one was inserted before,
            or None if the changelog entry has only after_id.
        :param after_id: ID of the paragraph the new one was inserted after,
            or None if the changelog entry has before_id.
        """
        super().__init__(op)
        self.before_id = before_id
        self.after_id = after_id


class RestoreOperation(Operation):
    """The whole document was returned to an earlier version."""

    def __init__(self, op: OperationType, version: Version) -> None:
        """
        Create a restore operation.

        :param op: Operation type.
        :param version: The version that was returned.
        """
        super().__init__(op)
        self.version: Version = (version[0], version[1])

    def to_json(self) -> dict[str, Version]:
        """
        Get the parameters for the browser.

        :return: The version that was returned.
        """
        return {"ver": self.version}


class ChangelogEntry:
    def __init__(
        self,
        par_id: str,
        ver: Version,
        op: str,
        time: str,
        group_id: int,
        op_params: dict | None,
    ):
        self.version: Version = (ver[0], ver[1])
        self.time = dateutil.parser.parse(time).replace(tzinfo=timezone.utc)
        self.op = Operation.from_type_dict(OperationType(op), op_params)
        self.group_id = group_id
        self.par_id = par_id
        self.par_hash: str | None = (op_params or {}).get("hash")
        """The hash of an added or deleted paragraph. Old entries do not have it."""
        self.undone = False
        """Whether the document was later returned to a version before this one."""
        self.same_save = False
        """Whether the same save made also the next newer change."""

    def is_same_save(self, later: "ChangelogEntry") -> bool:
        """
        Check whether one save has made this change and the next newer one.

        The changelog does not tell it, so it is concluded from the user and the time.
        Returning to a version is always a save of its own, and an undone change is never
        in the same save as one that was not undone.

        :param later: The next newer change.
        :return: Whether the save is the same.
        """
        return (
            self.group_id == later.group_id
            and self.undone == later.undone
            and (later.time - self.time).total_seconds() <= SAME_SAVE_SECONDS
            and not isinstance(self.op, RestoreOperation)
            and not isinstance(later.op, RestoreOperation)
        )

    def to_json(self):
        return {
            "ver": self.version,
            "time": self.time,
            "op": self.op.op.value,
            "group": db.session.get(UserGroup, self.group_id).name,
            "par_id": self.par_id,
            "op_params": self.op.to_json(),
            "undone": self.undone,
            "same_save": self.same_save,
        }
