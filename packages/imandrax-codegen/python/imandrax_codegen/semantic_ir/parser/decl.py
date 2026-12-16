"""MIR declaration -> SIR type declaration.

Port of `lib/semantic_ir/parser/decl.ml`.
"""

from __future__ import annotations

from imandrax_api.v2 import mir

from .. import types as sir
from .common import SirParseError, type_expr_of_mir_type


def parse_decl(decl: mir.Declaration) -> sir.TypeDecl:
    """Raises `SirParseError` if `decl` is not an algebraic or record type"""
    match decl:
        case mir.TypeDeclaration(type=ty_def):
            pass
        case mir.FunctionDeclaration():
            raise SirParseError('WIP: Fun')
        case _:
            raise SirParseError('parse_decl_to_semantic: expected Ty | Fun')

    name = ty_def.name.short_name
    type_params = [p.short_name for p in ty_def.parameters]
    match ty_def.kind:
        case mir.AlgebraicTypeKind(constructors=cs):
            return sir.Variant(
                name=name,
                type_params=type_params,
                constructors=[_variant_constructor(c) for c in cs],
            )
        case mir.RecordTypeKind(fields=fs):
            return sir.Record(
                name=name,
                type_params=type_params,
                fields=[
                    sir.RecordField(
                        name=f.name.short_name, ty=type_expr_of_mir_type(f.type)[0]
                    )
                    for f in fs
                ],
            )
        case _:
            raise SirParseError('WIP: not Algebraic and not Record')


def _variant_constructor(c: mir.ConstructorDefinition) -> sir.VariantConstructor:
    types = [type_expr_of_mir_type(a)[0] for a in c.arguments]
    fields: list[sir.VariantField]
    if c.labels is None:
        fields = [sir.Positional(ty) for ty in types]
    else:
        fields = [
            sir.Named(label.short_name, ty)
            for label, ty in zip(c.labels, types, strict=True)
        ]
    return sir.VariantConstructor(name=c.name.short_name, fields=fields)
