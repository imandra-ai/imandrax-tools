#!/usr/bin/env python
import sys
from enum import StrEnum
from pathlib import Path
from typing import Annotated

import typer
from imandrax_codegen.backend import Backend, code_of_art
from imandrax_codegen.gen_src import Lang, gen_test_cases
from imandrax_codegen.unparse import join_code_parts

app = typer.Typer(no_args_is_help=True, rich_markup_mode='markdown')


def _parse_lang(lang: str) -> Lang | Exception:
    if lang.lower() in ('typescript', 'ts'):
        return 'typescript'
    elif lang.lower() in ('python', 'py'):
        return 'python'
    return typer.BadParameter(
        f'Unsupported language: {lang}. Only TypeScript and Python are supported.'
    )


class Mode(StrEnum):
    model = 'model'
    decl = 'decl'
    fun_decomp = 'fun-decomp'


BackendOption = Annotated[
    Backend,
    typer.Option(
        '-b',
        '--backend',
        help='Artifact parser: `ocaml` (art_parse.exe) or `python` (imandrax_api.v2)',
    ),
]


def read_input(path: str) -> str:
    if path == '-':
        return sys.stdin.read()
    return Path(path).read_text()


def write_output(output: str | None, content: str) -> None:
    if output:
        Path(output).write_text(content)
    else:
        typer.echo(content, nl=not content.endswith('\n'))


@app.command()
def code_of_artifact(
    lang: Annotated[
        str,
        typer.Option('-l', '--lang', help='Target language'),
    ],
    input_path: Annotated[
        str,
        typer.Option('-i', '--input', help='Input artifact file (use "-" for stdin)'),
    ] = '-',
    output: Annotated[
        str | None,
        typer.Option('-o', '--output', help='Output file path (defaults to stdout)'),
    ] = None,
    mode: Annotated[
        Mode,
        typer.Option('-m', '--mode', help='Parse mode'),
    ] = Mode.model,
    backend: BackendOption = 'ocaml',
) -> None:
    """Generate source code from ImandraX artifact."""
    content = read_input(input_path)
    target_lang = _parse_lang(lang)
    if isinstance(target_lang, Exception):
        raise target_lang
    result = code_of_art(content, mode.value, target_lang, backend=backend)
    write_output(output, result)


def gen_test_command(
    iml_path: Annotated[
        str,
        typer.Argument(
            help='Path of IML file to generate test cases (use "-" for stdin)'
        ),
    ],
    function: Annotated[
        str,
        typer.Option(
            '-f', '--function', help='Name of function to generate test cases for'
        ),
    ],
    lang: Annotated[
        str,
        typer.Option('-l', '--lang', help='Target language'),
    ],
    output: Annotated[
        str | None,
        typer.Option('-o', '--output', help='Output file path (defaults to stdout)'),
    ] = None,
    backend: BackendOption = 'ocaml',
) -> None:
    """Typer command for generating test cases from IML."""
    iml = read_input(iml_path)
    if '@@@import' in iml:
        raise typer.BadParameter(
            'Import statements are not supported in IML files for test case generation.'
        )
    target_lang = _parse_lang(lang)
    if isinstance(target_lang, Exception):
        raise target_lang

    type_def, test_def = gen_test_cases(
        iml, lang=target_lang, decomp_name=function, backend=backend
    )
    result = join_code_parts([type_def, test_def])

    write_output(output, result)


app.command()(gen_test_command)

if __name__ == '__main__':
    app()
