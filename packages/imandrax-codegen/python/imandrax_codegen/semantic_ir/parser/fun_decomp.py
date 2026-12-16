"""MIR function decomposition -> SIR test suite.

Port of `lib/semantic_ir/parser/fun_decomp.ml`. Test inputs and expected
outputs come from the region metadata (`model`, `model_eval`), and docstrings
from its string form (`str`, present with `string_results=True`).
"""

from __future__ import annotations

from collections.abc import Mapping

from imandrax_api.v2 import mir

from .. import types as sir
from .common import SirParseError
from .term import parse_term

type _Meta = mir.Decomposition.Region.Meta


def format_invariant_constraints_as_markdown_list(
    invariant: str, constraints: list[str]
) -> str:
    """
    - invariant: <invariant>
    - constraints:
        - <constraint>
    """
    lines = [
        f'- invariant: {invariant}',
        '- constraints:',
        *(' ' * 4 + f'- {c}'.lstrip() for c in constraints),
    ]
    return '\n'.join(lines) + '\n'


def _meta_str(meta: _Meta, key: str) -> str:
    if not isinstance(meta, str):
        raise SirParseError(f'Never: {key} should be a meta string')
    return meta


def _invariant_and_constraints(str_meta: Mapping[str, _Meta]) -> tuple[str, list[str]]:
    invariant = _meta_str(str_meta['invariant'], 'invariant')
    constraints = str_meta['constraints']
    if not isinstance(constraints, tuple):
        raise SirParseError('Never: constraints should be a meta list')
    return invariant, [_meta_str(c, 'constraint') for c in constraints]


def parse_invariant_and_constraints(
    region: mir.Decomposition.Region,
) -> tuple[str, list[str]]:
    """The region's invariant and constraints as strings, if in its metadata"""
    match region.meta.get('str'):
        case Mapping() as str_meta:
            return _invariant_and_constraints(str_meta)
        case _:
            return '(unavailable)', ['(unavailable)']


def parse_region(
    region: mir.Decomposition.Region,
) -> tuple[list[tuple[str, mir.Term]], mir.Term]:
    """The region's model (argument name -> term) and model evaluation"""
    match region.meta['model']:
        case Mapping() as model_meta:
            model: list[tuple[str, mir.Term]] = []
            for arg_name, t in model_meta.items():
                if not isinstance(t, mir.Term):
                    raise SirParseError('Never: values of model assoc should be a term')
                model.append((arg_name, t))
        case _:
            raise SirParseError('Never: model should be an Assoc')

    model_eval = region.meta['model_eval']
    if not isinstance(model_eval, mir.Term):
        raise SirParseError('Never: model_eval should be a term')

    # Required here, unlike for the docstring
    match region.meta['str']:
        case Mapping() as str_meta:
            _invariant_and_constraints(str_meta)
        case _:
            raise SirParseError('Never: meta_str should be an Assoc')

    return model, model_eval


def parse_fun_decomp(decomp: mir.Decomposition) -> list[sir.TestDecl]:
    f_name = decomp.id.short_name
    tests: list[sir.TestDecl] = []
    for i, region in enumerate(decomp.regions, start=1):
        name = f'test_{i}'
        invariant, constraints = parse_invariant_and_constraints(region)
        docstr = (
            f'{name}\n\n'
            f'{format_invariant_constraints_as_markdown_list(invariant, constraints)}'
        )
        match region.status:
            case mir.FeasibilityCheckFailedStatus(message=reason):
                tests.append(sir.Infeasible(name, f_name, docstr, reason))
            case mir.UnknownStatus():
                tests.append(
                    sir.Infeasible(name, f_name, docstr, 'feasibility unknown')
                )
            case mir.FeasibleStatus():
                model, model_eval = parse_region(region)
                f_args = [(arg_name, *parse_term(t)) for arg_name, t in model]
                tests.append(
                    sir.Feasible(
                        name=name,
                        f_name=f_name,
                        f_args=f_args,
                        f_output=parse_term(model_eval),
                        docstr=docstr,
                    )
                )
    return tests
