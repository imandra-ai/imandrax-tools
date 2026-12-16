"""Pure-Python counterpart of `art_parse` (no `art_parse.exe`).

Decodes artifacts with `imandrax_api.v2` and ports the OCaml MIR -> SIR -> AST
stages. Same interface as `art_parse`; kept side by side with it for comparison.
Python output only: TypeScript is not ported yet.
"""

from __future__ import annotations

import base64
from typing import Any, Literal

import imandrax_codegen.ast_types as ast_types
import yaml
from imandrax_api import lib
from imandrax_api.bindings import artmsg_pb2
from imandrax_api.v2 import mir
from imandrax_api.v2.interface import Artifact as V2Artifact
from imandrax_api_models import Artifact
from imandrax_codegen.adapters.python.transform import (
    ast_stmts_of_sir_value_assignment,
    dict_of_test_suite,
    func_def_of_test_decl,
    stmts_of_sir_type_decl,
)
from imandrax_codegen.backend import Lang, Mode
from imandrax_codegen.semantic_ir.parser.decl import parse_decl
from imandrax_codegen.semantic_ir.parser.fun_decomp import parse_fun_decomp
from imandrax_codegen.semantic_ir.parser.model import parse_model
from imandrax_codegen.semantic_ir.types import InfeasibleRegionBehavior

TestFormat = Literal['function', 'dict']
"""`function`: one test function per region (OCaml CLI default);
`dict`: one `tests` dict (OCaml `--as-dict`)"""

# Decoding
# ========


def _b64decode(s: str) -> bytes:
    """Decode standard or URL-safe base64, padded or not"""
    s = s.strip().replace('-', '+').replace('_', '/')
    return base64.b64decode(s + '=' * (-len(s) % 4))


def _v2_artifact(art: str | Artifact) -> V2Artifact:
    """Read an artifact given as YAML/JSON text (as the OCaml CLI takes) or a model"""
    if isinstance(art, Artifact):
        kind, api_version = art.kind, art.api_version
        data = art.data if isinstance(art.data, bytes) else _b64decode(art.data)
    else:
        # JSON is a subset of YAML
        d: dict[str, Any] = yaml.safe_load(art) if art.strip() else {}
        if not d:
            raise ValueError('Empty input')
        kind, api_version, data = d['kind'], d['api_version'], _b64decode(d['data'])
    return V2Artifact.of_raw(
        artmsg_pb2.Artifact(kind=kind, data=data, api_version=api_version)
    )


def _decode_model(art: V2Artifact) -> mir.Model:
    return mir.Model.of_lib(
        art.decode_as(lib.Common_Model_t_poly[lib.Mir_Term, lib.Mir_Type])
    )


def _decode_decl(art: V2Artifact) -> mir.Declaration:
    # `lib.Mir_Decl` is a union, which `decode_as` does not take
    match lib.read_artifact_data(art.data, art.kind):
        case (
            lib.Common_Decl_t_poly_Fun()
            | lib.Common_Decl_t_poly_Ty()
            | lib.Common_Decl_t_poly_Theorem()
            | lib.Common_Decl_t_poly_Rule_spec()
            | lib.Common_Decl_t_poly_Verify()
        ) as d:
            return mir.declaration_of_lib(d)
        case d:
            raise ValueError(
                f"Artifact of kind '{art.kind}' decoded to unexpected type '{type(d)}'"
            )


def _decode_fun_decomp(art: V2Artifact) -> mir.Decomposition:
    return mir.Decomposition.of_lib(
        art.decode_as(lib.Common_Fun_decomp_t_poly[lib.Mir_Term, lib.Mir_Type])
    )


# Main
# ====


def ast_of_art(
    art: str | Artifact,
    mode: Mode,
    *,
    test_format: TestFormat = 'function',
    infeasible_behavior: InfeasibleRegionBehavior = InfeasibleRegionBehavior.RAISE,
) -> list[ast_types.stmt]:
    """Python AST of an artifact

    Args:
        art: the artifact, as YAML/JSON text or a model
        mode: what the artifact holds
        test_format: for `fun-decomp`, see `TestFormat`
        infeasible_behavior: for `fun-decomp` with `function` tests, what the
            test of an infeasible region does
    """
    v2_art = _v2_artifact(art)
    match mode:
        case 'model':
            return ast_stmts_of_sir_value_assignment(parse_model(_decode_model(v2_art)))
        case 'decl':
            return stmts_of_sir_type_decl(parse_decl(_decode_decl(v2_art)))
        case 'fun-decomp':
            suite = parse_fun_decomp(_decode_fun_decomp(v2_art))
            match test_format:
                case 'function':
                    return [
                        func_def_of_test_decl(t, infeasible_behavior) for t in suite
                    ]
                case 'dict':
                    return [dict_of_test_suite(suite)]


def code_of_art(art: str | Artifact, mode: Mode, lang: Lang) -> str:
    """Generate source code from an artifact"""
    match lang:
        case 'python':
            from imandrax_codegen.unparse import format_code, gen_preamble, unparse

            body = unparse(ast_of_art(art, mode))
            return format_code(gen_preamble(body) + body)
        case 'typescript':
            raise NotImplementedError('typescript is not ported yet')


__all__ = ['TestFormat', 'ast_of_art', 'code_of_art']
