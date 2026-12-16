"""MIR model -> SIR value assignment.

Port of `lib/semantic_ir/parser/model.ml`.
"""

from __future__ import annotations

from imandrax_api.v2 import mir

from .. import types as sir
from .common import SirParseError, type_expr_of_mir_type
from .term import parse_term


def parse_model(model: mir.Model) -> sir.ValueAssignment:
    match list(model.constants.items()):
        case []:
            raise SirParseError('No constants')
        case [(app_sym, term)]:
            pass
        case consts:
            raise SirParseError(
                f'more than 1 const, not supported\n len = {len(consts)}'
            )
    # The applied symbol's type keeps type variables that the term's type
    # loses, e.g. for `let w = []`
    type_annot, _ = type_expr_of_mir_type(app_sym.type)
    _, value = parse_term(term)
    return sir.ValueAssignment(var_name=app_sym.id.short_name, ty=type_annot, tm=value)
