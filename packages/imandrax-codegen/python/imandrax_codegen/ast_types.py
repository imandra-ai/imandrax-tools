"""AST Types

This module closely follows the structure from lib/ast.ml with
dataclass decorators added.
"""

from __future__ import annotations

from pydantic import ConfigDict
from pydantic.dataclasses import dataclass

_CONFIG = ConfigDict(arbitrary_types_allowed=True)


@dataclass(config=_CONFIG)
class AST:
    pass


@dataclass(config=_CONFIG)
class mod(AST):
    pass


@dataclass(config=_CONFIG)
class Module(mod):
    body: list[stmt]


@dataclass(config=_CONFIG)
class stmt:
    # lineno: int
    # col_offset: int
    # end_lineno: int | None
    # end_col_offset: int | None
    pass


@dataclass(config=_CONFIG)
class ClassDef(stmt):
    name: str
    bases: list[expr]
    keywords: list[keyword]
    body: list[stmt]
    decorator_list: list[expr]


@dataclass(config=_CONFIG)
class Assign(stmt):
    targets: list[expr]
    value: expr
    type_comment: str | None


@dataclass(config=_CONFIG)
class AugAssign(stmt):
    target: Name | Attribute | Subscript
    op: operator
    value: expr


@dataclass(config=_CONFIG)
class AnnAssign(stmt):
    target: Name | Attribute | Subscript
    annotation: expr
    value: expr | None
    simple: int


@dataclass(config=_CONFIG)
class Expr(stmt):
    # L792
    value: expr


@dataclass(config=_CONFIG)
class Pass(stmt):
    pass


@dataclass(config=_CONFIG)
class Raise(stmt):
    exc: expr | None
    cause: expr | None


@dataclass(config=_CONFIG)
class expr(AST):
    pass
    # lineno: int
    # col_offset: int
    # end_lineno: int | None
    # end_col_offset: int | None


@dataclass(config=_CONFIG)
class BoolOp(expr):
    op: boolop
    values: list[expr]


@dataclass(config=_CONFIG)
class BinOp(expr):
    left: expr
    op: operator
    right: expr


@dataclass(config=_CONFIG)
class UnaryOp(expr):
    op: unaryop
    operand: expr


@dataclass(config=_CONFIG)
class Dict(expr):
    keys: list[expr | None]
    values: list[expr]


@dataclass(config=_CONFIG)
class Set(expr):
    elts: list[expr]


@dataclass(config=_CONFIG)
class Call(expr):
    # L1024
    func: expr
    args: list[expr]
    keywords: list[keyword]


# original: `_ConstantValue: typing_extensions.TypeAlias = ...`
type _ConstantValue = (
    str | bytes | bool | int | float | complex | None
    # | EllipsisType
)


@dataclass(config=_CONFIG)
class Constant(expr):
    # L1037
    value: _ConstantValue
    kind: str | None


@dataclass(config=_CONFIG)
class Attribute(expr):
    value: expr
    attr: str
    ctx: expr_context


@dataclass(config=_CONFIG)
class Subscript(expr):
    # L1139
    value: expr
    slice: expr
    ctx: expr_context


@dataclass(config=_CONFIG)
class Name(expr):
    # L1162
    id: str
    ctx: expr_context


@dataclass(config=_CONFIG)
class List(expr):
    # L1175
    elts: list[expr]
    ctx: expr_context


@dataclass(config=_CONFIG)
class Tuple(expr):
    # L1185
    elts: list[expr]
    ctx: expr_context
    # dims: list[expr]


@dataclass(config=_CONFIG)
class expr_context(AST):
    pass


@dataclass(config=_CONFIG)
class Load(expr_context):
    # L1239
    pass


@dataclass(config=_CONFIG)
class Store(expr_context):
    pass


@dataclass(config=_CONFIG)
class Del(expr_context):
    pass


@dataclass(config=_CONFIG)
class boolop(AST):
    pass


@dataclass(config=_CONFIG)
class And(boolop):
    pass


@dataclass(config=_CONFIG)
class Or(boolop):
    pass


@dataclass(config=_CONFIG)
class operator(AST):
    pass


@dataclass(config=_CONFIG)
class Add(operator):
    pass


@dataclass(config=_CONFIG)
class Sub(operator):
    pass


@dataclass(config=_CONFIG)
class Mult(operator):
    pass


@dataclass(config=_CONFIG)
class MatMult(operator):
    pass


@dataclass(config=_CONFIG)
class Div(operator):
    pass


@dataclass(config=_CONFIG)
class Mod(operator):
    pass


@dataclass(config=_CONFIG)
class Pow(operator):
    pass


@dataclass(config=_CONFIG)
class LShift(operator):
    pass


@dataclass(config=_CONFIG)
class RShift(operator):
    pass


@dataclass(config=_CONFIG)
class BitOr(operator):
    pass


@dataclass(config=_CONFIG)
class BitXor(operator):
    pass


@dataclass(config=_CONFIG)
class BitAnd(operator):
    pass


@dataclass(config=_CONFIG)
class FloorDiv(operator):
    pass


@dataclass(config=_CONFIG)
class unaryop(AST):
    pass


@dataclass(config=_CONFIG)
class Invert(unaryop):
    pass


@dataclass(config=_CONFIG)
class Not(unaryop):
    pass


@dataclass(config=_CONFIG)
class UAdd(unaryop):
    pass


@dataclass(config=_CONFIG)
class USub(unaryop):
    pass


@dataclass(config=_CONFIG)
class cmpop(AST):
    pass


@dataclass(config=_CONFIG)
class Eq(cmpop):
    pass


@dataclass(config=_CONFIG)
class NotEq(cmpop):
    pass


@dataclass(config=_CONFIG)
class Lt(cmpop):
    pass


@dataclass(config=_CONFIG)
class LtE(cmpop):
    pass


@dataclass(config=_CONFIG)
class Gt(cmpop):
    pass


@dataclass(config=_CONFIG)
class GtE(cmpop):
    pass


@dataclass(config=_CONFIG)
class Is(cmpop):
    pass


@dataclass(config=_CONFIG)
class IsNot(cmpop):
    pass


@dataclass(config=_CONFIG)
class In(cmpop):
    pass


@dataclass(config=_CONFIG)
class NotIn(cmpop):
    pass


@dataclass(config=_CONFIG)
class arg(AST):
    # lineno: int
    # col_offset: int
    # end_lineno: int | None
    # end_col_offset: int | None
    arg: str
    annotation: expr | None
    type_comment: str | None


@dataclass(config=_CONFIG)
class keyword(AST):
    # lineno: int
    # col_offset: int
    # end_lineno: int | None
    # end_col_offset: int | None
    arg: str | None
    value: expr


@dataclass(config=_CONFIG)
class arguments(AST):
    posonlyargs: list[arg]
    args: list[arg]
    vararg: arg | None
    kwonlyargs: list[arg]
    kw_defaults: list[expr | None]
    kwarg: arg | None
    defaults: list[expr]


@dataclass(config=_CONFIG)
class Lambda(expr):
    args: arguments
    body: expr


@dataclass(config=_CONFIG)
class type_param(AST):
    # lineno: int
    # col_offset: int
    # end_lineno: int
    # end_col_offset: int
    pass


@dataclass(config=_CONFIG)
class TypeVar(type_param):
    name: str
    bound: expr | None
    default_value: expr | None


@dataclass(config=_CONFIG)
class ParamSpec(type_param):
    name: str
    default_value: expr | None


@dataclass(config=_CONFIG)
class TypeVarTuple(type_param):
    name: str
    default_value: expr | None


@dataclass(config=_CONFIG)
class FunctionDef(stmt):
    name: str
    args: arguments
    body: list[stmt]
    decorator_list: list[expr]
    returns: expr | None
    type_comment: str | None
    type_params: list[type_param]


@dataclass(config=_CONFIG)
class alias(AST):
    name: str
    asname: str | None
    # lineno: int
    # col_offset: int
    # end_lineno: int | None
    # end_col_offset: int | None


@dataclass(config=_CONFIG)
class Assert(stmt):
    test: expr
    msg: expr | None


@dataclass(config=_CONFIG)
class Import(stmt):
    names: list[alias]


@dataclass(config=_CONFIG)
class ImportFrom(stmt):
    module: str | None
    names: list[alias]
    level: int


@dataclass(config=_CONFIG)
class Compare(expr):
    left: expr
    ops: list[cmpop]
    comparators: list[expr]
