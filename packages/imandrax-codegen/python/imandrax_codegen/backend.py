"""Choose the artifact parser: the OCaml one (`art_parse`) or the pure-Python one
(`art_parse_v2`).

Each is imported only when used: importing `art_parse` fails when
`art_parse.exe` is missing, which must not stop the Python backend.
"""

from __future__ import annotations

from typing import TYPE_CHECKING, Literal

if TYPE_CHECKING:
    from imandrax_api_models import Artifact
    from imandrax_codegen import ast_types

Mode = Literal['fun-decomp', 'model', 'decl']
Lang = Literal['python', 'typescript']
Backend = Literal['ocaml', 'python']
"""`ocaml`: `art_parse.exe`; `python`: `imandrax_api.v2` and the Python port"""


def ast_of_art(
    art: str | Artifact, mode: Mode, backend: Backend = 'ocaml'
) -> list[ast_types.stmt]:
    match backend:
        case 'ocaml':
            from imandrax_codegen import art_parse

            return art_parse.ast_of_art(art, mode)
        case 'python':
            from imandrax_codegen import art_parse_v2

            return art_parse_v2.ast_of_art(art, mode)


def code_of_art(
    art: str | Artifact, mode: Mode, lang: Lang, backend: Backend = 'ocaml'
) -> str:
    """Generate source code from an artifact"""
    match backend:
        case 'ocaml':
            from imandrax_codegen import art_parse

            return art_parse.code_of_art(art, mode, lang)
        case 'python':
            from imandrax_codegen import art_parse_v2

            return art_parse_v2.code_of_art(art, mode, lang)
