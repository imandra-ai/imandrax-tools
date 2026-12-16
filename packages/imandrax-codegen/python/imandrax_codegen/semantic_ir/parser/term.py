"""MIR term -> SIR value.

Port of `lib/semantic_ir/parser/term.ml`. The OCaml returns `Error` for some
cases and `failwith`s for others; both raise `SirParseError` here.
"""

from __future__ import annotations

from imandrax_api.v2 import mir

from .. import types as sir
from .common import SirParseError, char_of_bools, type_expr_of_mir_type


def parse_term(term: mir.Term) -> tuple[sir.TypeExpr, sir.Value]:
    """Parse a MIR term to a type annotation and a SIR value"""
    ty = term.type
    match term:
        case mir.Constant(value=c):
            return _parse_const(c)

        case mir.Tuple(elements=elems):
            parsed = [parse_term(t) for t in elems]
            return (
                sir.TTuple([a for a, _ in parsed]),
                sir.VTuple([v for _, v in parsed]),
            )

        case mir.Record(rows=rows):
            match ty:
                case mir.ConstructedType(constructor=c):
                    ty_name = c.short_name
                case _:
                    raise SirParseError('Never: ty should be a constr')
            record_type, _ = type_expr_of_mir_type(ty)
            fields = [
                (field_sym.id.short_name, parse_term(t)[1]) for field_sym, t in rows
            ]
            return record_type, sir.VRecord(type_name=ty_name, fields=fields)

        case mir.Construct(arguments=args) if _constr_name(ty) == 'LChar.t':
            return _parse_lchar(ty, args)

        case mir.Construct(arguments=args) if _constr_name(ty) == 'list':
            return _parse_list(ty, args)

        case mir.Construct(constructor=c, arguments=args):
            name = c.id.short_name
            variant_type, _ = type_expr_of_mir_type(ty)
            arg_values = [parse_term(a)[1] for a in args]
            value: sir.Value = (
                # Option's None maps to unit
                sir.VConst(sir.CUnit())
                if name == 'None'
                else sir.VConstruct(constructor=name, args=arg_values)
            )
            return variant_type, value

        case mir.Apply(function=f, arguments=args):
            return _parse_map(ty, f, args)

        case _:
            raise SirParseError('case other than const, construct, or apply')


def _constr_name(ty: mir.Type) -> str | None:
    match ty:
        case mir.ConstructedType(constructor=c):
            return c.short_name
        case _:
            return None


def _parse_const(c: mir.Const) -> tuple[sir.TypeExpr, sir.Value]:
    match c:
        case mir.BoolConst(value=b):
            return sir.TBase('bool'), sir.VConst(sir.CBool(b))
        case mir.FloatConst(value=f):
            return sir.TBase('float'), sir.VConst(sir.CFloat(f))
        case mir.RationalConst(value=q):
            # Same as the OCaml `Z.to_float num /. Z.to_float den`, not
            # `float(q)`, which rounds once and can differ in the last bit.
            f = float(q.numerator) / float(q.denominator)
            return sir.TBase('float'), sir.VConst(sir.CFloat(f))
        case mir.IntConst(value=n):
            return sir.TBase('int'), sir.VConst(sir.CInt(n))
        case mir.StringConst(value=s):
            return sir.TBase('str'), sir.VConst(sir.CString(s))
        case mir.UidConst() | mir.RealApproxConst():
            raise SirParseError(f'unhandled const {c}')


def _parse_lchar(
    ty: mir.Type, args: tuple[mir.Term, ...]
) -> tuple[sir.TypeExpr, sir.Value]:
    assert isinstance(ty, mir.ConstructedType)
    if ty.arguments:
        raise SirParseError('Never: LChar.t should have no args')
    bools: list[bool] = []
    for a in args:
        match parse_term(a)[1]:
            case sir.VConst(sir.CBool(b)):
                bools.append(b)
            case _:
                raise SirParseError('LChar.t args must be boolean constants')
    return sir.TBase('char'), sir.VConst(sir.CChar(char_of_bools(bools)))


def _parse_list(
    ty: mir.Type, args: tuple[mir.Term, ...]
) -> tuple[sir.TypeExpr, sir.Value]:
    """Nil has no construct args; cons has the head and the tail (a list)"""
    assert isinstance(ty, mir.ConstructedType)
    if len(ty.arguments) != 1:
        raise SirParseError(
            f'Never: list should have only 1 arg, got {len(ty.arguments)}'
        )
    elem_type, _ = type_expr_of_mir_type(ty.arguments[0])
    list_type = sir.TApp('list', [elem_type])

    values = [parse_term(a)[1] for a in args]
    match values:
        case []:
            return list_type, sir.VList([])
        case [head, sir.VList(tail)]:
            return list_type, sir.VList([head, *tail])
        case [_, _]:
            raise SirParseError(
                'Never: tail of cons list should be a VList after parsing'
            )
        case [_]:
            raise SirParseError('Never: single element list for non-Nil')
        case _:
            raise SirParseError('Never: more than 2 elements list for non-Nil')


def _sym_name(t: mir.Term) -> str | None:
    match t:
        case mir.Symbol(symbol=s):
            return s.id.short_name
        case _:
            return None


def _parse_map(
    ty: mir.Type, f: mir.Term, args: tuple[mir.Term, ...]
) -> tuple[sir.TypeExpr, sir.Value]:
    """Parse nested `Map.add' (... (Map.add' (Map.const d) k1 v1) ...) kn vn`"""
    match ty:
        case mir.ConstructedType(constructor=c, arguments=(key_ty, val_ty)) if (
            c.short_name == 'Map.t'
        ):
            pass
        case _:
            raise SirParseError('Non-map Apply term view')
    key_ty_expr, _ = type_expr_of_mir_type(key_ty)
    val_ty_expr, _ = type_expr_of_mir_type(val_ty)
    map_type = sir.TApp('Map.t', [key_ty_expr, val_ty_expr])

    # Outermost `Map.add'` first
    pairs: list[tuple[mir.Term, mir.Term]] = []
    while True:
        match _sym_name(f):
            case "Map.add'":
                if len(args) != 3:
                    raise SirParseError(
                        "Never: Map.add' should have exactly 3 terms in the l, "
                        f'but got {len(args)}'
                    )
                inner, k, v = args
                pairs.append((k, v))
                match inner:
                    case mir.Apply(function=f, arguments=args):
                        pass
                    case _:
                        raise SirParseError(
                            "Never: Map.add' first term should be Apply"
                        )
            case 'Map.const':
                if len(args) != 1:
                    raise SirParseError(
                        'Never: Map.const should have exactly 1 term in the l'
                    )
                default = args[0]
                break
            case _:
                raise SirParseError("Never: Map.add' or Map.const not found")

    _, default_val = parse_term(default)
    entries = [(parse_term(k)[1], parse_term(v)[1]) for k, v in reversed(pairs)]
    return map_type, sir.VMap(default=default_val, entries=entries)
