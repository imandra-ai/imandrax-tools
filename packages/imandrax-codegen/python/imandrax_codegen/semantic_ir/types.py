"""Language-neutral Semantic IR (SIR).

Port of `lib/semantic_ir/types.ml`. Forms the OCaml defines but no parser
produces (`VName`, `VBinOp`, `VIfThenElse`, `bin_op`, the `Alias` type
declaration) are left out.
"""

from __future__ import annotations

from dataclasses import dataclass
from enum import StrEnum
from functools import reduce

# Type
# ====


@dataclass(frozen=True, slots=True)
class TBase:
    """Base type: int, bool, MyType"""

    name: str


@dataclass(frozen=True, slots=True)
class TVar:
    """Type variable: 'a, 'b"""

    name: str


@dataclass(frozen=True, slots=True)
class TApp:
    """Type application: list[int], option['a]"""

    name: str
    args: list[TypeExpr]


@dataclass(frozen=True, slots=True)
class TTuple:
    """Tuple type: (int, bool)"""

    elems: list[TypeExpr]


@dataclass(frozen=True, slots=True)
class TArrow:
    """Function type: int -> bool"""

    arg: TypeExpr
    ret: TypeExpr


type TypeExpr = TBase | TVar | TApp | TTuple | TArrow


def type_var_names_of_type_expr(ty_expr: TypeExpr) -> list[str]:
    """Type variable names in `ty_expr`, in the OCaml order, duplicates kept.

    Mirrors `type_var_names_of_type_expr`: each variable is prepended to the
    accumulator, and an arrow concatenates two traversals that both start
    from the same accumulator.
    """

    def helper(acc: list[str], te: TypeExpr) -> list[str]:
        match te:
            case TVar(name):
                return [name, *acc]
            case TApp(_, args):
                return reduce(helper, args, acc)
            case TTuple(elems):
                return reduce(helper, elems, acc)
            case TArrow(arg, ret):
                return helper(acc, arg) + helper(acc, ret)
            case TBase():
                return acc

    return helper([], ty_expr)


def uniq(xs: list[str]) -> list[str]:
    """`CCList.uniq ~eq:String.equal`: drop an element if it occurs again later"""
    return [x for i, x in enumerate(xs) if x not in xs[i + 1 :]]


# Type declaration
# ================


@dataclass(frozen=True, slots=True)
class Positional:
    """Positional variant field"""

    ty: TypeExpr


@dataclass(frozen=True, slots=True)
class Named:
    """Named variant field (inline record)"""

    name: str
    ty: TypeExpr


type VariantField = Positional | Named


@dataclass(frozen=True, slots=True)
class VariantConstructor:
    name: str
    fields: list[VariantField]


@dataclass(frozen=True, slots=True)
class RecordField:
    name: str
    ty: TypeExpr


@dataclass(frozen=True, slots=True)
class Variant:
    name: str
    type_params: list[str]
    constructors: list[VariantConstructor]


@dataclass(frozen=True, slots=True)
class Record:
    name: str
    type_params: list[str]
    fields: list[RecordField]


type TypeDecl = Variant | Record


# Value
# =====


@dataclass(frozen=True, slots=True)
class CInt:
    value: int


@dataclass(frozen=True, slots=True)
class CFloat:
    value: float


@dataclass(frozen=True, slots=True)
class CBool:
    value: bool


@dataclass(frozen=True, slots=True)
class CString:
    value: str


@dataclass(frozen=True, slots=True)
class CChar:
    value: str
    """A single character"""


@dataclass(frozen=True, slots=True)
class CUnit:
    pass


type ConstValue = CInt | CFloat | CBool | CString | CChar | CUnit


@dataclass(frozen=True, slots=True)
class VConst:
    const: ConstValue


@dataclass(frozen=True, slots=True)
class VTuple:
    elems: list[Value]


@dataclass(frozen=True, slots=True)
class VList:
    elems: list[Value]


@dataclass(frozen=True, slots=True)
class VRecord:
    type_name: str
    fields: list[tuple[str, Value]]


@dataclass(frozen=True, slots=True)
class VConstruct:
    constructor: str
    args: list[Value]


@dataclass(frozen=True, slots=True)
class VMap:
    default: Value
    entries: list[tuple[Value, Value]]


type Value = VConst | VTuple | VList | VRecord | VConstruct | VMap


@dataclass(frozen=True, slots=True)
class ValueAssignment:
    var_name: str
    ty: TypeExpr
    tm: Value

    def type_var(self) -> list[str]:
        """Type variables of the value's type"""
        return type_var_names_of_type_expr(self.ty)


# Test declaration
# ================


class InfeasibleRegionBehavior(StrEnum):
    """What the test of an infeasible region does"""

    RAISE = 'raise'
    PASS = 'pass'


@dataclass(frozen=True, slots=True)
class Feasible:
    name: str
    f_name: str
    f_args: list[tuple[str, TypeExpr, Value]]
    f_output: tuple[TypeExpr, Value]
    docstr: str


@dataclass(frozen=True, slots=True)
class Infeasible:
    name: str
    f_name: str
    docstr: str
    reason: str


type TestDecl = Feasible | Infeasible
