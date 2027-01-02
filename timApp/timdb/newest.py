"""
Helpers for choosing the newest (or oldest) row by its timestamp.

Ids do not tell the creation order: imported rows (for example by ``/importAnswers``) keep their original
timestamp but get a new id, and rows created on other machines can have any id. The newest row is therefore
chosen by its timestamp, and the id only breaks ties.
"""

from typing import Any

from sqlalchemy import ColumnElement, UnaryExpression
from sqlalchemy.dialects.postgresql import aggregate_order_by, array_agg
from sqlalchemy.orm import InstrumentedAttribute


def newest_first(
    time_column: InstrumentedAttribute[Any], id_column: InstrumentedAttribute[int]
) -> tuple[UnaryExpression[Any], UnaryExpression[int]]:
    """
    Returns the ORDER BY terms that put the newest row first.

    :param time_column: The timestamp column that tells the order, for example ``Answer.answered_on``.
    :param id_column: The id column that breaks ties between equal timestamps.
    :return: The terms ``time_column DESC, id_column DESC``.
    """
    return time_column.desc(), id_column.desc()


def newest_id(
    id_column: InstrumentedAttribute[int],
    time_column: InstrumentedAttribute[Any],
    where: ColumnElement[bool] | None = None,
    oldest: bool = False,
) -> ColumnElement[int]:
    """
    Returns an aggregate that gives the id of the newest row in each group of a GROUP BY query.

    This replaces ``func.max(id_column)``. The SQL is
    ``(array_agg(id ORDER BY time DESC, id DESC) FILTER (WHERE ...))[1]``.
    If no row of a group matches ``where``, the value is NULL, like ``max`` gives.

    :param id_column: The id column whose value is returned.
    :param time_column: The timestamp column that tells the order.
    :param where: An optional condition: only the rows that match it are considered.
    :param oldest: If True, gives the id of the oldest row instead of the newest.
    :return: The aggregate expression.
    """
    order = (
        (time_column.asc(), id_column.asc())
        if oldest
        else newest_first(time_column, id_column)
    )
    agg = array_agg(aggregate_order_by(id_column, *order))  # type: ignore[no-untyped-call]
    if where is None:
        return agg[1]
    return agg.filter(where)[1]
