from pathlib import Path
from typing import Any, Literal, assert_never

from imandrax_api_models import (  # noqa: F401, RUF100
    Artifact,
    DecomposeRes,
    EvalRes,
    GetDeclsRes,
    InstanceRes,
    VerifyRes,
)
from imandrax_api_models.client import ImandraXClient, get_imandrax_client
from imandrax_api_models.proto_models.decomp import (
    ByName,
    Decomp,
    prune,
)
from imandrax_codegen.unparse import (
    format_code,
    gen_preamble,
    unparse,
)
from iml_query.processing import extract_type_decl_names

from .backend import Backend, Lang, Mode, ast_of_art, code_of_art

curr_dir = Path(__file__).parent


# TODO: Not used
def _get_fun_arg_types(  # pyright: ignore[reportUnusedFunction]
    fun_name: str,
    iml: str,
    c: ImandraXClient,
) -> list[str] | None:
    """Get the argument types of a function."""
    tc_res = c.typecheck(iml)
    name_ty_map = {ty.name: ty.ty for ty in tc_res.types}
    if fun_name not in name_ty_map:
        return None

    return list(map(lambda s: s.strip(), name_ty_map[fun_name].split('->')))


class GenSourceCodeError(ValueError):
    pass


def gen_source_code(
    model_res: DecomposeRes | VerifyRes | InstanceRes,
    lang: Lang,
    decls_res: GetDeclsRes,
    backend: Backend = 'ocaml',
) -> tuple[str, str] | GenSourceCodeError:
    mode: Mode
    art: Artifact

    match model_res:
        case DecomposeRes():
            mode = 'fun-decomp'
            if model_res.artifact is None:
                return GenSourceCodeError('No artifact in decompose response')
            art = model_res.artifact
        case VerifyRes():
            mode = 'model'
            if (
                model_res.refuted is None
                or (model_res.refuted.model is None)
                or (model_res.refuted.model.artifact is None)
            ):
                return GenSourceCodeError(
                    'No refuted model artifact in verify response'
                )
            art = model_res.refuted.model.artifact
        case InstanceRes():
            mode = 'model'
            if (
                model_res.sat is None
                or (model_res.sat.model is None)
                or (model_res.sat.model.artifact is None)
            ):
                return GenSourceCodeError(
                    'No satisfiable model artifact in instance response'
                )
            art = model_res.sat.model.artifact

    match lang:
        case 'typescript':
            type_def_srcs = [
                code_of_art(decl.artifact, mode='decl', lang=lang, backend=backend)
                for decl in decls_res.decls
            ]
            src_body = code_of_art(art, mode=mode, lang=lang, backend=backend)
            return (
                '\n'.join(type_def_srcs),
                src_body,
            )
        case 'python':
            type_defs_stmts = [
                ast_of_art(decl.artifact, mode='decl', backend=backend)
                for decl in decls_res.decls
            ]
            type_def_stmts = [stmt for stmts in type_defs_stmts for stmt in stmts]
            body_stmts = ast_of_art(art, mode=mode, backend=backend)
            type_def_src = unparse(type_def_stmts) if type_def_stmts else ''
            src_body = format_code(unparse(body_stmts))

            full_src = type_def_src + '\n' + src_body
            preamble = gen_preamble(
                full_src, future_annotations=(len(type_def_stmts) != 0)
            )
            type_def_src_w_imports = format_code(preamble + type_def_src)
            return (type_def_src_w_imports, src_body)


def _ensure_pruned(plan: Decomp) -> Decomp:
    """Make sure the regions of `plan` are pruned.

    Only pruned (feasibility-checked) regions carry the witness model that
    test cases are sampled from.
    """
    match plan:
        case ByName():
            return plan.model_copy(update={'prune': True})
        case _:
            return prune(plan)


# Main
# ====================


def gen_test_cases(
    iml: str,
    lang: Lang,
    # <one-of>
    decomp_name: str | None = None,
    other_decomp_kwargs: dict[str, Any] | None = None,
    decomp_plan: Decomp | None = None,
    # </one-of>
    compute_timeout: int | None = None,
    imandrax_api_key: str | None = None,
    imandrax_env: Literal['dev', 'prod'] | None = None,
    imandrax_url: str | None = None,
    backend: Backend = 'ocaml',
) -> tuple[str, str]:
    """Decomp, get decl, and generate test cases as source code.

    `[@@decomp]` attributes in `iml` are ignored, so pass the decomposition explicitly.

    Exactly one of `decomp_name` (optionally with `other_decomp_kwargs`) or
    `decomp_plan` must be given.

    Args:
        iml: input IML code to evaluate
        lang: target language (python or typescript)
        decomp_name: name of the function to decompose
        other_decomp_kwargs: additional keyword arguments for `decompose`, only
            valid with `decomp_name`
        decomp_plan: decomposition plan for `decompose_full`, which can be
            composite (merge, combine, ...)
        compute_timeout: server-side timeout of the decomposition, in seconds
        imandrax_api_key: API key, required for Imandra's cloud; defaults to
            $IMANDRAX_API_KEY or ~/.config/imandrax/api_key, which are never sent
            to a self-hosted server
        imandrax_env: Imandra's cloud deployment, 'dev' or 'prod'
        imandrax_url: URL of the ImandraX server, e.g. a self-hosted one. The URL
            is `imandrax_url` > $IMANDRAX_URL > `imandrax_env` > $IMANDRAX_ENV >
            ~/.config/imandrax/config.toml
        backend: artifact parser, `ocaml` (`art_parse.exe`) or `python`
            (`imandrax_api.v2`); see `imandrax_codegen.backend`

    Return:
        Tuple of (type declarations, test case definition)
    """
    if (decomp_name is None) == (decomp_plan is None):
        raise ValueError('Exactly one of `decomp_name` or `decomp_plan` must be given')
    if decomp_plan is not None and other_decomp_kwargs is not None:
        raise ValueError(
            '`other_decomp_kwargs` can only be given together with `decomp_name`'
        )

    with get_imandrax_client(
        auth_token=imandrax_api_key, env=imandrax_env, url=imandrax_url
    ) as c:
        # Eval IML
        eval_res: EvalRes = c.eval_src(iml)
        if eval_res.success is not True:
            error_msgs = [repr(err.msg) for err in eval_res.errors]
            raise ValueError(f'Failed to evaluate source code: {error_msgs}')

        # Decomp
        # Since v20:
        # - `prune=True` is required to get concrete sample points
        # - `string_results=True` is required: the artifact parser `art-parse`
        #   relies on the region string-representations being stored in the meta.
        decomp_res: DecomposeRes
        if decomp_plan is not None:
            decomp_res = c.decompose_full(
                _ensure_pruned(decomp_plan),
                string_results=True,
                compute_timeout=compute_timeout,
            )
        else:
            assert decomp_name is not None, 'Never'
            decomp_kwargs: dict[str, Any] = (other_decomp_kwargs or {}) | {
                'prune': True,
                'string_results': True,
            }
            if compute_timeout is not None:
                decomp_kwargs['compute_timeout'] = compute_timeout
            decomp_res = c.decompose(decomp_name, **decomp_kwargs)

        decomp_art = decomp_res.artifact
        assert decomp_art, 'No artifact returned from decompose'

        # Get type declarations
        arg_types: list[str] = extract_type_decl_names(iml)
        decls: GetDeclsRes = c.get_decls(arg_types)

    src_res = gen_source_code(decomp_res, lang, decls, backend=backend)
    if isinstance(src_res, GenSourceCodeError):
        raise src_res
    else:
        return src_res


def gen_counter_example(
    iml: str,
    vg_src: str,
    vg_type: Literal['verify', 'instance'],
    lang: Lang,
    vg_hint: str | None = None,
    imandrax_api_key: str | None = None,
    imandrax_env: Literal['dev', 'prod'] | None = None,
    imandrax_url: str | None = None,
    backend: Backend = 'ocaml',
) -> tuple[str, str]:
    """Decomp, get decl, and generate test cases as source code.

    Args:
        imandrax_api_key: API key, required for Imandra's cloud; defaults to
            $IMANDRAX_API_KEY or ~/.config/imandrax/api_key, which are never sent
            to a self-hosted server
        imandrax_env: Imandra's cloud deployment, 'dev' or 'prod'
        imandrax_url: URL of the ImandraX server, e.g. a self-hosted one. The URL
            is `imandrax_url` > $IMANDRAX_URL > `imandrax_env` > $IMANDRAX_ENV >
            ~/.config/imandrax/config.toml
        backend: artifact parser, `ocaml` (`art_parse.exe`) or `python`
            (`imandrax_api.v2`); see `imandrax_codegen.backend`

    Return:
        Tuple of (type declarations, test case definition)
    """

    with get_imandrax_client(
        auth_token=imandrax_api_key, env=imandrax_env, url=imandrax_url
    ) as c:
        # Eval IML
        eval_res: EvalRes = c.eval_src(iml)
        if eval_res.success is not True:
            error_msgs = [repr(err.msg) for err in eval_res.errors]
            raise ValueError(f'Failed to evaluate source code: {error_msgs}')

        #  VG
        match vg_type:
            case 'verify':
                model_res = c.verify_src(vg_src, vg_hint)
            case 'instance':
                model_res = c.instance_src(vg_src, vg_hint)
            case _:
                assert_never(vg_type)

        # Get type declarations
        arg_types: list[str] = extract_type_decl_names(iml)
        decls: GetDeclsRes = c.get_decls(arg_types)

    src_res = gen_source_code(model_res, lang, decls, backend=backend)
    if isinstance(src_res, GenSourceCodeError):
        raise src_res
    else:
        return src_res


if __name__ == '__main__':
    import dotenv

    dotenv.load_dotenv()
    iml = """
    let f x = x + 1
    """

    instance_src = 'fun x -> f x = 2'

    res = '\n'.join(
        gen_counter_example(
            iml=iml, vg_src=instance_src, vg_type='instance', lang='python'
        )
    )
    print(res)
