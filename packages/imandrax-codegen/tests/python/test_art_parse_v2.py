"""Differential test: the pure-Python pipeline (`art_parse_v2`) against the
OCaml one (`art_parse`, via `art_parse.exe`), on every test artifact.
"""

import json
import subprocess
from collections.abc import Callable
from pathlib import Path
from typing import Any, Literal

import pytest
import yaml
from imandrax_codegen import art_parse, art_parse_v2
from imandrax_codegen.ast_deserialize import stmts_of_json
from imandrax_codegen.backend import Mode
from imandrax_codegen.semantic_ir.parser.common import SirParseError
from imandrax_codegen.semantic_ir.types import InfeasibleRegionBehavior

DATA_DIR = Path(__file__).parent.parent / 'data' / 'art'


def _load(p: Path) -> dict[str, Any]:
    return yaml.safe_load(p.read_text())


def _cases() -> list[Any]:
    """(mode, artifact as JSON text), with the ids the artifacts get"""
    cases: list[Any] = []
    for p in sorted((DATA_DIR / 'model').rglob('*.yaml')):
        art = _load(p)
        cases.append(
            pytest.param('model', json.dumps(art), id=str(p.relative_to(DATA_DIR)))
        )
    for p in sorted((DATA_DIR / 'decl').glob('*.yaml')):
        for i, decl in enumerate(_load(p)['get_decls_res']['decls']):
            cases.append(
                pytest.param(
                    'decl',
                    json.dumps(decl['artifact']),
                    id=f'{p.relative_to(DATA_DIR)}[{i}]',
                )
            )
    for p in sorted((DATA_DIR / 'fun_decomp').glob('*.yaml')):
        art = _load(p)['decomp_res']['artifact']
        cases.append(
            pytest.param('fun-decomp', json.dumps(art), id=str(p.relative_to(DATA_DIR)))
        )
    return cases


CASES = _cases()
FUN_DECOMP_CASES = [c for c in CASES if c.values[0] == 'fun-decomp']


OCAML_ERROR_PREFIX = 'Failed to run parser: Error: '


def _outcome[T](
    f: Callable[[], T],
) -> tuple[Literal['ok'], T] | tuple[Literal['error'], str]:
    """The result, or the error message without the OCaml wrapper's prefix"""
    try:
        return 'ok', f()
    except SirParseError as e:
        return 'error', str(e)
    except RuntimeError as e:
        msg = str(e)
        if not msg.startswith(OCAML_ERROR_PREFIX):
            raise
        return 'error', msg.removeprefix(OCAML_ERROR_PREFIX).rstrip('\n')


@pytest.mark.parametrize(('mode', 'art'), CASES)
def test_ast(mode: Mode, art: str) -> None:
    assert _outcome(lambda: art_parse_v2.ast_of_art(art, mode)) == _outcome(
        lambda: art_parse.ast_of_art(art, mode)
    )


@pytest.mark.parametrize(('mode', 'art'), CASES)
def test_code(mode: Mode, art: str) -> None:
    assert _outcome(lambda: art_parse_v2.code_of_art(art, mode, 'python')) == _outcome(
        lambda: art_parse.code_of_art(art, mode, 'python')
    )


def _ocaml_ast(art: str, *flags: str) -> Any:
    """`art_parse.exe` with flags `art_parse` does not pass"""
    out = subprocess.run(
        [art_parse.CODEGEN_EXE_PATH, '-', '-', '--mode', 'fun-decomp', *flags],
        input=art,
        text=True,
        capture_output=True,
        check=True,
    ).stdout
    return stmts_of_json(out)


@pytest.mark.parametrize(('mode', 'art'), FUN_DECOMP_CASES)
def test_fun_decomp_as_dict(mode: Mode, art: str) -> None:
    assert art_parse_v2.ast_of_art(art, mode, test_format='dict') == _ocaml_ast(
        art, '--as-dict'
    )


@pytest.mark.parametrize(('mode', 'art'), FUN_DECOMP_CASES)
def test_fun_decomp_infeasible_pass(mode: Mode, art: str) -> None:
    assert art_parse_v2.ast_of_art(
        art, mode, infeasible_behavior=InfeasibleRegionBehavior.PASS
    ) == _ocaml_ast(art, '--on-infeasible', 'pass')
