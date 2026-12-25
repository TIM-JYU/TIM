from typing import TYPE_CHECKING, Optional

from sqlalchemy import BigInteger, UniqueConstraint, ForeignKey, Index
from sqlalchemy.orm import mapped_column, Mapped, relationship

from timApp.timdb.sqa import db

if TYPE_CHECKING:
    from timApp.item.block import Block
    from timApp.answer.answer import Answer


class AnswerTag(db.Model):
    """Tags for an Answer.

    TODO: Answer should be a Block and the tags would then come from the tag table.
    """

    id: Mapped[int] = mapped_column(BigInteger, primary_key=True)
    answer_id: Mapped[int] = mapped_column(ForeignKey("answer.id"))
    tag: Mapped[str]


class AnswerUpload(db.Model):
    """Associates uploaded files (Block with type BlockType.AnswerUpload) with Answers."""

    upload_block_id: Mapped[int] = mapped_column(
        ForeignKey("block.id"), primary_key=True
    )
    answer_id: Mapped[Optional[int]] = mapped_column(ForeignKey("answer.id"))

    block: Mapped["Block"] = relationship(back_populates="answerupload")
    answer: Mapped[Optional["Answer"]] = relationship(back_populates="uploads")

    def __init__(self, block, answer=None):
        self.block = block
        self.answer = answer


class UserAnswer(db.Model):
    """Associates Users with Answers."""

    id: Mapped[int] = mapped_column(BigInteger, primary_key=True)
    answer_id: Mapped[int] = mapped_column(ForeignKey("answer.id"))
    user_id: Mapped[int] = mapped_column(ForeignKey("useraccount.id"))

    __table_args__ = (
        UniqueConstraint("answer_id", "user_id"),
        # Finds a user's answers without scanning all answers to the task.
        Index("ix_useranswer_user_id_answer_id", "user_id", "answer_id"),
    )
