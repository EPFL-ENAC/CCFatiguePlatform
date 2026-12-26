"""
Turn the search of the visitors into conditions for the database.

Used by the page that searches the experiments.
"""
from decimal import Decimal
from distutils.util import strtobool
from typing import Any, List, Optional

from sqlalchemy import Enum, and_, or_
from sqlalchemy.sql.schema import Column
from sqlalchemy.sql.sqltypes import Boolean, Integer, Numeric, String


def get_where_clauses(query: Optional[str], table) -> List[Any]:
    """Return the conditions of filters such as "experiment_type:FA;fracture:true"."""
    if not query:
        return []
    return [__get_where_clause(q, table) for q in query.split(";")]


def get_text_clause(pattern: str, table) -> Any:
    """
    Return the condition "one of the columns looks like this".

    The text is never read as a filter, because a visitor can type ":" or ";".
    """
    return or_(
        *[column.cast(String).ilike(pattern) for column in table.__table__.columns]
    )


def __get_where_clause(query: str, table) -> Any:
    if ":" not in query:
        return get_text_clause(query, table)

    key, expression = query.split(":", 1)

    # Special key handling
    if key == "fracture":
        if expression == "true":
            return or_(
                table.fa_experiment_type == "fracture",
                table.qs_experiment_type == "fracture",
            )
        elif expression == "false":
            return and_(
                or_(
                    table.fa_experiment_type != "fracture",
                    table.fa_experiment_type.is_(None),
                ),
                or_(
                    table.qs_experiment_type != "fracture",
                    table.qs_experiment_type.is_(None),
                ),
            )
        else:
            raise ValueError(f"Invalid value for 'fracture': {expression}")

    # NOT handling
    negate = False
    if key.startswith("-"):
        key = key[1:]
        negate = True

    column: Column[Any] = table.__dict__[key]
    clause = __get_predicate(column, expression)
    return ~clause if negate else clause


def __get_predicate(column: Column[Any], expression: str) -> Any:
    if "&" in expression:
        return and_(*[__get_predicate(column, e) for e in expression.split("&")])
    if "," in expression:
        return column.in_(expression.split(","))
    if "<<" in expression:
        [min, max] = expression.split("<<", 2)
        return column.between(Decimal(min), Decimal(max))
    if expression.startswith("<"):
        return column < int(expression[1:])
    if expression.startswith(">"):
        return column > int(expression[1:])
    if isinstance(column.type, Enum):
        return column == expression
    if isinstance(column.type, String):
        return column.ilike(expression)
    if isinstance(column.type, Integer):
        return column == int(expression)
    if isinstance(column.type, Numeric):
        return column == Decimal(expression)
    if isinstance(column.type, Boolean):
        return column == bool(strtobool(expression))
    return column == expression
