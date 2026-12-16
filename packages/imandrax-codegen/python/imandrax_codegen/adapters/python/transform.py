"""SIR -> Python AST (`imandrax_codegen.ast_types`).

Port of `lib/adapters/python/transform.ml`, with the helpers it uses from
`ast.ml` and `config.ml`. Builds the nodes the OCaml would have
serialized to JSON for `ast_deserialize`, so both pipelines unparse alike.
"""

from __future__ import annotations

from dataclasses import dataclass

from imandrax_codegen import ast_types as ast
from imandrax_codegen.semantic_ir import types as sir

# Config
# ======

TYPE_NAME_MAPPING: dict[str, str] = {
    'int': 'int',
    'bool': 'bool',
    'string': 'str',
    'LChar.t': 'str',
    'char': 'str',
    'unit': 'None',
    'Map.t': 'defaultdict',
}


def map_type_name(name: str) -> str:
    return TYPE_NAME_MAPPING.get(name, name)


# AST helpers
# ===========


def mk_name_expr(id: str) -> ast.expr:
    return ast.Name(id=id, ctx=ast.Load())


def mk_string_expr(s: str) -> ast.expr:
    return ast.Constant(value=s, kind=None)


def tuple_of_exprs(exprs: list[ast.expr]) -> ast.expr:
    return ast.Tuple(elts=exprs, ctx=ast.Load())


def tuple_annot_of_annots(annots: list[ast.expr]) -> ast.expr:
    """`(int, str)` -> `tuple[int, str]`"""
    return ast.Subscript(
        value=mk_name_expr('tuple'), slice=tuple_of_exprs(annots), ctx=ast.Load()
    )


def list_of_exprs(exprs: list[ast.expr]) -> ast.expr:
    return ast.List(elts=exprs, ctx=ast.Load())


def empty_arguments() -> ast.arguments:
    return ast.arguments(
        posonlyargs=[],
        args=[],
        vararg=None,
        kwonlyargs=[],
        kw_defaults=[],
        kwarg=None,
        defaults=[],
    )


def mk_dataclass_value(
    name: str, *, args: list[ast.expr], kwargs: list[tuple[str, ast.expr]]
) -> ast.expr:
    """`Foo`, `5`, `y='hello'` -> `Foo(5, y='hello')`"""
    return ast.Call(
        func=mk_name_expr(name),
        args=args,
        keywords=[ast.keyword(arg=k, value=v) for k, v in kwargs],
    )


def mk_defaultdict_value(
    default: ast.expr, key_val_pairs: list[tuple[ast.expr, ast.expr]]
) -> ast.expr:
    """`defaultdict(lambda: default)` or `defaultdict(lambda: default, {k: v})`"""
    default_factory = ast.Lambda(args=empty_arguments(), body=default)
    args: list[ast.expr] = [default_factory]
    if key_val_pairs:
        args.append(
            ast.Dict(
                keys=[k for k, _ in key_val_pairs],
                values=[v for _, v in key_val_pairs],
            )
        )
    return ast.Call(func=mk_name_expr('defaultdict'), args=args, keywords=[])


def mk_raise_exception(exception_class: str, msg: str) -> ast.stmt:
    """`raise Exception('msg')`"""
    return ast.Raise(
        exc=ast.Call(
            func=mk_name_expr(exception_class), args=[mk_string_expr(msg)], keywords=[]
        ),
        cause=None,
    )


def mk_assert_eq(left: ast.expr, right: ast.expr) -> ast.stmt:
    return ast.Assert(
        test=ast.Compare(left=left, ops=[ast.Eq()], comparators=[right]), msg=None
    )


def mk_docstring(s: str) -> ast.stmt:
    return ast.Expr(value=mk_string_expr(s))


def mk_generic_type_annot(name: str, type_vars: list[str]) -> ast.expr:
    """`Foo`, `[A, B]` -> `Foo[A, B]`; `Foo`, `[]` -> `Foo`"""
    match type_vars:
        case []:
            return mk_name_expr(name)
        case [one]:
            slice_ = mk_name_expr(one)
        case _:
            slice_ = tuple_of_exprs([mk_name_expr(v) for v in type_vars])
    return ast.Subscript(value=mk_name_expr(name), slice=slice_, ctx=ast.Load())


# The OCaml `Ast.type_expr`, used for dataclass fields:
# `A` is `Base('A')`, `A[B, C]` is `Generic('A', [Base('B'), Base('C')])`


@dataclass(frozen=True, slots=True)
class Base:
    name: str


@dataclass(frozen=True, slots=True)
class Generic:
    name: str
    args: list[AstTypeExpr]


type AstTypeExpr = Base | Generic


def type_annot_of_type_expr(te: AstTypeExpr) -> ast.expr:
    match te:
        case Base(name):
            return mk_name_expr(name)
        case Generic(name, args):
            arg_exprs = [type_annot_of_type_expr(a) for a in args]
            match arg_exprs:
                case []:
                    raise ValueError('Never: empty type arg exprs')
                case [one]:
                    slice_ = one
                case _:
                    slice_ = tuple_of_exprs(arg_exprs)
            return ast.Subscript(value=mk_name_expr(name), slice=slice_, ctx=ast.Load())


def mk_dataclass_def(
    name: str, base_type_vars: list[str], rows: list[tuple[str, AstTypeExpr]]
) -> ast.stmt:
    """`@dataclass class Foo(Generic[A, B]): x: int` (`pass` when no rows)"""
    body: list[ast.stmt] = [
        ast.AnnAssign(
            target=ast.Name(id=field_name, ctx=ast.Load()),
            annotation=type_annot_of_type_expr(ty),
            value=None,
            simple=1,
        )
        for field_name, ty in rows
    ] or [ast.Pass()]
    bases = [mk_generic_type_annot('Generic', base_type_vars)] if base_type_vars else []
    return ast.ClassDef(
        name=name,
        bases=bases,
        keywords=[],
        body=body,
        decorator_list=[mk_name_expr('dataclass')],
    )


def mk_union_def(name: str, member_types: list[ast.expr]) -> ast.stmt:
    """`Status`, `str`, `int` -> `Status = str | int`"""
    if not member_types:
        raise ValueError('def_union: empty union')
    value, *rest = member_types
    for right in rest:
        value = ast.BinOp(left=value, op=ast.BitOr(), right=right)
    return ast.Assign(targets=[mk_name_expr(name)], value=value, type_comment=None)


# Transform
# =========


def annot_of_sir_type_expr(te: sir.TypeExpr) -> ast.expr:
    """SIR type expression -> Python type annotation"""
    match te:
        case sir.TBase(name):
            return mk_name_expr(map_type_name(name))
        case sir.TVar(name):
            return mk_name_expr(name)
        case sir.TApp(name, args):
            mapped = mk_name_expr(map_type_name(name))
            match args:
                case []:
                    return mapped
                case [single]:
                    return ast.Subscript(
                        value=mapped,
                        slice=annot_of_sir_type_expr(single),
                        ctx=ast.Load(),
                    )
                case _:
                    return ast.Subscript(
                        value=mapped,
                        slice=tuple_of_exprs([annot_of_sir_type_expr(a) for a in args]),
                        ctx=ast.Load(),
                    )
        case sir.TTuple(elems):
            return tuple_annot_of_annots([annot_of_sir_type_expr(e) for e in elems])
        case sir.TArrow(arg, ret):
            # Callable[[arg], ret]
            return ast.Subscript(
                value=mk_name_expr('Callable'),
                slice=tuple_of_exprs([
                    list_of_exprs([annot_of_sir_type_expr(arg)]),
                    annot_of_sir_type_expr(ret),
                ]),
                ctx=ast.Load(),
            )


def stmts_of_type_params(params: list[str]) -> list[ast.stmt]:
    """`a = TypeVar('a')` for each parameter"""
    return [
        ast.Assign(
            targets=[mk_name_expr(p)],
            value=ast.Call(
                func=mk_name_expr('TypeVar'),
                args=[mk_string_expr(p)],
                keywords=[],
            ),
            type_comment=None,
        )
        for p in params
    ]


def ast_const_of_sir_const(c: sir.ConstValue) -> ast.expr:
    match c:
        case sir.CInt(v):
            return ast.Constant(value=v, kind=None)
        case sir.CFloat(v):
            return ast.Constant(value=v, kind=None)
        case sir.CBool(v):
            return ast.Constant(value=v, kind=None)
        case sir.CString(v) | sir.CChar(v):
            return ast.Constant(value=v, kind=None)
        case sir.CUnit():
            return ast.Constant(value=None, kind=None)


def ast_expr_of_sir_value(v: sir.Value) -> ast.expr:
    match v:
        case sir.VConst(c):
            return ast_const_of_sir_const(c)
        case sir.VTuple(elems):
            return tuple_of_exprs([ast_expr_of_sir_value(e) for e in elems])
        case sir.VList(elems):
            return list_of_exprs([ast_expr_of_sir_value(e) for e in elems])
        case sir.VRecord(type_name, fields):
            return mk_dataclass_value(
                type_name,
                args=[],
                kwargs=[(name, ast_expr_of_sir_value(fv)) for name, fv in fields],
            )
        case sir.VConstruct(constructor, args):
            return mk_dataclass_value(
                constructor, args=[ast_expr_of_sir_value(a) for a in args], kwargs=[]
            )
        case sir.VMap(default, entries):
            return mk_defaultdict_value(
                ast_expr_of_sir_value(default),
                [
                    (ast_expr_of_sir_value(k), ast_expr_of_sir_value(val))
                    for k, val in entries
                ],
            )


def ast_stmts_of_sir_value_assignment(va: sir.ValueAssignment) -> list[ast.stmt]:
    """TypeVar definitions, then `var: Type = value`"""
    assign = ast.AnnAssign(
        target=ast.Name(id=va.var_name, ctx=ast.Load()),
        annotation=annot_of_sir_type_expr(va.ty),
        value=ast_expr_of_sir_value(va.tm),
        simple=1,
    )
    return [*stmts_of_type_params(va.type_var()), assign]


def ast_type_expr_of_sir(te: sir.TypeExpr) -> AstTypeExpr:
    """SIR type expression -> dataclass field type"""
    match te:
        case sir.TBase(name):
            return Base(map_type_name(name))
        case sir.TVar(name):
            return Base(name)
        case sir.TApp(name, []):
            return Base(map_type_name(name))
        case sir.TApp(name, args):
            return Generic(map_type_name(name), [ast_type_expr_of_sir(a) for a in args])
        case sir.TTuple(elems):
            return Generic('tuple', [ast_type_expr_of_sir(e) for e in elems])
        case sir.TArrow(arg, ret):
            return Generic(
                'Callable',
                [
                    Generic('list', [ast_type_expr_of_sir(arg)]),
                    ast_type_expr_of_sir(ret),
                ],
            )


def _constructor_type_params(vc: sir.VariantConstructor) -> list[str]:
    return sir.uniq([
        v for f in vc.fields for v in sir.type_var_names_of_type_expr(f.ty)
    ])


def dataclass_decl_of_variant_constructor(
    type_params: list[str], vc: sir.VariantConstructor
) -> ast.stmt:
    rows: list[tuple[str, AstTypeExpr]] = []
    for i, f in enumerate(vc.fields):
        match f:
            case sir.Positional(ty):
                rows.append((f'arg{i}', ast_type_expr_of_sir(ty)))
            case sir.Named(name, ty):
                rows.append((name, ast_type_expr_of_sir(ty)))
    return mk_dataclass_def(vc.name, type_params, rows)


def stmts_of_sir_type_decl(decl: sir.TypeDecl) -> list[ast.stmt]:
    match decl:
        case sir.Variant(name, type_params, constructors):
            # Each constructor is generic over the type variables of its own fields
            params_by_constr = [
                (vc, _constructor_type_params(vc)) for vc in constructors
            ]
            constructor_defs = [
                dataclass_decl_of_variant_constructor(params, vc)
                for vc, params in params_by_constr
            ]
            union_def = mk_union_def(
                name,
                [
                    mk_generic_type_annot(vc.name, params)
                    for vc, params in params_by_constr
                ],
            )
            return [*stmts_of_type_params(type_params), *constructor_defs, union_def]
        case sir.Record(name, type_params, fields):
            rows = [(rf.name, ast_type_expr_of_sir(rf.ty)) for rf in fields]
            return [
                *stmts_of_type_params(type_params),
                mk_dataclass_def(name, type_params, rows),
            ]


def _test_func_def(name: str, body: list[ast.stmt]) -> ast.stmt:
    return ast.FunctionDef(
        name=name,
        args=empty_arguments(),
        body=body,
        decorator_list=[],
        returns=None,
        type_comment=None,
        type_params=[],
    )


def func_def_of_test_decl(
    test_decl: sir.TestDecl,
    infeasible_behavior: sir.InfeasibleRegionBehavior = sir.InfeasibleRegionBehavior.RAISE,
) -> ast.stmt:
    """A test function: call the function, compare with the expected value

    ```python
    def test_1():
        \"\"\"docstr\"\"\"
        result: T = f(x=...)
        expected: T = ...
        assert result == expected
    ```
    """
    match test_decl:
        case sir.Infeasible(name=name, docstr=docstr, reason=reason):
            match infeasible_behavior:
                case sir.InfeasibleRegionBehavior.RAISE:
                    tail = mk_raise_exception(
                        'Exception', f'Infeasible region: {reason}'
                    )
                case sir.InfeasibleRegionBehavior.PASS:
                    tail = ast.Pass()
            return _test_func_def(name, [mk_docstring(docstr), tail])
        case sir.Feasible(name, f_name, f_args, (out_ty, out_val), docstr):
            annot = annot_of_sir_type_expr(out_ty)
            call = ast.Call(
                func=mk_name_expr(f_name),
                args=[],
                keywords=[
                    ast.keyword(arg=arg_name, value=ast_expr_of_sir_value(tm))
                    for arg_name, _, tm in f_args
                ],
            )
            return _test_func_def(
                name,
                [
                    mk_docstring(docstr),
                    ast.AnnAssign(
                        target=ast.Name(id='result', ctx=ast.Load()),
                        annotation=annot,
                        value=call,
                        simple=1,
                    ),
                    ast.AnnAssign(
                        target=ast.Name(id='expected', ctx=ast.Load()),
                        annotation=annot,
                        value=ast_expr_of_sir_value(out_val),
                        simple=1,
                    ),
                    mk_assert_eq(mk_name_expr('result'), mk_name_expr('expected')),
                ],
            )


def dict_of_test_decl(test_decl: sir.TestDecl) -> ast.expr:
    """`{'infeasible': reason}` or `{'input_kwargs': {...}, 'expected': ...}`"""
    match test_decl:
        case sir.Infeasible(reason=reason):
            return ast.Dict(
                keys=[mk_string_expr('infeasible')], values=[mk_string_expr(reason)]
            )
        case sir.Feasible(f_args=f_args, f_output=(_, out_val)):
            input_kwargs = ast.Dict(
                keys=[mk_string_expr(arg_name) for arg_name, _, _ in f_args],
                values=[ast_expr_of_sir_value(tm) for _, _, tm in f_args],
            )
            return ast.Dict(
                keys=[mk_string_expr('input_kwargs'), mk_string_expr('expected')],
                values=[input_kwargs, ast_expr_of_sir_value(out_val)],
            )


def dict_of_test_suite(test_suite: list[sir.TestDecl]) -> ast.stmt:
    """`tests: dict[str, dict[str, Any]] = {'test_1': {...}, ...}`"""
    annot = ast.Subscript(
        value=mk_name_expr('dict'),
        slice=tuple_of_exprs([
            mk_name_expr('str'),
            ast.Subscript(
                value=mk_name_expr('dict'),
                slice=tuple_of_exprs([mk_name_expr('str'), mk_name_expr('Any')]),
                ctx=ast.Load(),
            ),
        ]),
        ctx=ast.Load(),
    )
    return ast.AnnAssign(
        target=ast.Name(id='tests', ctx=ast.Load()),
        annotation=annot,
        value=ast.Dict(
            keys=[mk_string_expr(t.name) for t in test_suite],
            values=[dict_of_test_decl(t) for t in test_suite],
        ),
        simple=1,
    )
