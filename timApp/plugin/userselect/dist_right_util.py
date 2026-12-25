import json
from dataclasses import dataclass
from datetime import datetime
from typing import Literal, Callable

from sqlalchemy import select

from timApp.answer.answer import Answer, newest_answer_id
from timApp.answer.answer_models import UserAnswer
from timApp.item.distribute_rights import (
    RightOp,
    ConfirmOp,
    QuitOp,
    UndoQuitOp,
    UnlockOp,
    ChangeTimeOp,
    register_right_impl,
    UndoConfirmOp,
)
from timApp.timdb.sqa import run_sql
from timApp.user.user import User
from timApp.util.get_fields import get_fields_and_users, RequestedGroups
from timApp.util.utils import get_current_time
from tim_common.marshmallow_dataclass import class_schema


@dataclass
class DistributeRightAction:
    operation: Literal[
        "confirm",
        "quit",
        "unlock",
        "changetime",
        "undoquit",
        "undoconfirm",
    ]
    target: str | list[str]
    timestamp: datetime | None = None
    minutes: float = 0.0
    distNetworkTargetField: str | None = None
    distNetworkTarget: str | None = None

    @property
    def timestamp_or_now(self) -> datetime:
        return self.timestamp or get_current_time()


DistributeRightActionSchema = class_schema(DistributeRightAction)


RIGHT_TO_OP: dict[str, Callable[[DistributeRightAction, str], RightOp]] = {
    "confirm": lambda r, usr: ConfirmOp(
        type="confirm",
        email=usr,
        timestamp=r.timestamp_or_now,
    ),
    "quit": lambda r, usr: QuitOp(
        type="quit",
        email=usr,
        timestamp=r.timestamp_or_now,
    ),
    "undoquit": lambda r, usr: UndoQuitOp(
        type="undoquit",
        email=usr,
        timestamp=r.timestamp_or_now,
    ),
    "unlock": lambda r, usr: UnlockOp(
        type="unlock",
        email=usr,
        timestamp=r.timestamp_or_now,
    ),
    "changetime": lambda r, usr: ChangeTimeOp(
        type="changetime",
        email=usr,
        secs=int(r.minutes * 60),
        timestamp=r.timestamp_or_now,
    ),
    "undoconfirm": lambda r, usr: UndoConfirmOp(
        type="undoconfirm",
        email=usr,
        timestamp=r.timestamp_or_now,
    ),
}


def apply_dist_right_actions(
    user_acc: User, dist_right: list[DistributeRightAction]
) -> list[str]:
    """
    Applies the distribution right actions for a user. If an action names a target field,
    the target comes from the user's newest valid answer (by the answer time) to that field.

    :param user_acc: The user whose rights are changed.
    :param dist_right: The actions to apply.
    :return: The error messages.
    """
    errors = []

    task_ids = set(
        a.distNetworkTargetField for a in dist_right if a.distNetworkTargetField
    )
    target_by_task = {}

    if task_ids:
        sub = (
            select(newest_answer_id().label("max_id"))
            .join(UserAnswer)
            .filter(
                (UserAnswer.user_id == user_acc.id)
                & (Answer.task_id.in_(task_ids))
                & (Answer.valid.is_(True))
            )
            .group_by(Answer.task_id)
            .subquery()
        )

        target_by_task = {
            tid: json.loads(a).get("c", None)
            for tid, a in run_sql(
                select(Answer.task_id, Answer.content).join(
                    sub, Answer.id == sub.c.max_id
                )
            )
        }

    for distribute in dist_right:
        convert = RIGHT_TO_OP[distribute.operation]
        right_op = convert(distribute, user_acc.email)
        dist_network_target = target_by_task.get(
            distribute.distNetworkTargetField, None
        )
        if dist_network_target is None:
            dist_network_target = distribute.distNetworkTarget

        apply_errors = register_right_impl(
            right_op,
            distribute.target,
            distribute_network_target=dist_network_target,
        )

        if isinstance(right_op, QuitOp):
            # Ignore failing to undo twice. It is an error but it's not strictly an issue for UserSelect
            # However, do this only for QuitOp to prevent other issues like trying to confirm users who has already quit
            # TODO: Don't depend on string matching to filter out the error
            apply_errors = [
                e for e in apply_errors if "Cannot register a non-UndoQuitOp" not in e
            ]

        errors.extend(apply_errors)

    return errors
