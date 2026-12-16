"""Shared helpers for the MIR -> SIR parsers.

Port of `lib/semantic_ir/parser/common_.ml` (only what the ported parsers use).
"""

from __future__ import annotations

from imandrax_api.v2 import mir

from .. import types as sir


class SirParseError(ValueError):
    """A MIR term or type the SIR parser does not handle (OCaml `Error`/`failwith`)"""


def char_of_bools(bools: list[bool]) -> str:
    """Convert 8 booleans, most significant bit first, to a character"""
    if len(bools) != 8:
        raise SirParseError('bools_to_char: list must contain exactly 8 booleans')
    ascii_value = 0
    for b in bools:
        ascii_value = (ascii_value << 1) | int(b)
    return chr(ascii_value)


def type_expr_of_mir_type(ty: mir.Type) -> tuple[sir.TypeExpr, list[str]]:
    """Convert a MIR type to a SIR type expression

    Port of `type_expr_of_mir_ty_view`.

    Returns:
        The type expression, and the type parameter names it uses, deduplicated
        keeping the last occurrence (`CCList.uniq`).
    """

    def helper(t: mir.Type, params_acc: list[str]) -> tuple[sir.TypeExpr, list[str]]:
        match t:
            case mir.ConstructedType(constructor=c, arguments=args):
                name = c.short_name
                if not args:
                    return sir.TBase(name), params_acc
                parsed = [helper(a, []) for a in args]
                arg_exprs = [e for e, _ in parsed]
                arg_params = [p for _, ps in parsed for p in ps]
                return sir.TApp(name, arg_exprs), params_acc + arg_params
            case mir.TypeVariable(name=v):
                return sir.TVar(v.short_name), [v.short_name, *params_acc]
            case mir.ArrowType(domain=dom, codomain=cod):
                left_expr, left_params = helper(dom, [])
                right_expr, right_params = helper(cod, [])
                return (
                    sir.TArrow(left_expr, right_expr),
                    params_acc + left_params + right_params,
                )
            case mir.TupleType(elements=elems):
                parsed = [helper(e, []) for e in elems]
                return (
                    sir.TTuple([e for e, _ in parsed]),
                    params_acc + [p for _, ps in parsed for p in ps],
                )

    ty_expr, params = helper(ty, [])
    return ty_expr, sir.uniq(params)
