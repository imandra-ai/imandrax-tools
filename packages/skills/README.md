# Skills

[Agent skills](https://platform.claude.com/docs/en/agents-and-tools/agent-skills/overview) for working with IML / ImandraX.

| Skill | Use it when | Talks to ImandraX through |
| --- | --- | --- |
| [`codelogician`](./codelogician) | you use the `codelogician` CLI | `codelogician` / `codelogician-lite` CLI |
| [`imandrax`](./imandrax) | you use ImandraX directly from code | `imandrax-api` (Python) / `@imandra/imandrax-api` (TypeScript) client libraries |

Both skills carry the same IML knowledge (language guide, prelude reference, verification, region decomposition). They differ in name, description, and which interface they point the agent to. Install one; installing both makes them compete for the same requests.

## Install

### With `npx skills`

```bash
npx skills add imandra-ai/imandrax-tools/packages/skills/codelogician
# or
npx skills add imandra-ai/imandrax-tools/packages/skills/imandrax
```

### Manually

Copy the skill directory into your agent's skills directory. The directory name must match the skill's `name` (`codelogician` or `imandrax`).

```bash
git clone --depth 1 https://github.com/imandra-ai/imandrax-tools.git
SKILL=codelogician   # or imandrax

# Claude Code, for all your projects
cp -R imandrax-tools/packages/skills/$SKILL ~/.claude/skills/$SKILL

# Claude Code, for one project (commit it to share with your team)
cp -R imandrax-tools/packages/skills/$SKILL <project>/.claude/skills/$SKILL

# Other agents that read .agents/skills/
cp -R imandrax-tools/packages/skills/$SKILL <project>/.agents/skills/$SKILL
```

To update, replace the directory with the newer copy.

### Check it is installed

In Claude Code, run `/skills` and look for `codelogician` or `imandrax`. Any agent should pick the skill up when you mention IML, Imandra, ImandraX or CodeLogician.

## Prerequisites

The skills tell the agent how to call ImandraX. The agent still needs a way to reach it and an API key.

1. Set an API key in the environment the agent runs in: `IMANDRAX_API_KEY` or `IMANDRA_UNI_KEY`.
2. Install the interface for your skill.
   - `codelogician`: install the CLI, which provides both `codelogician` and `codelogician-lite`. Use one of:
     ```bash
     curl -fsSL https://codelogician.dev/codelogician/install.sh | sh
     uv tool install codelogician
     pip install codelogician
     ```
     Check it with `codelogician-lite --help`.
   - `imandrax`: add the client library to your project: `imandrax-api` from PyPI, or `@imandra/imandrax-api` from npm. See [client-libraries.md](./imandrax/client-libraries.md).

## For maintainers

Both directories are generated. Don't edit them here: changes are overwritten on the next `dune build`.

- Sources: `packages/codelogician-skill/templates/skill/src/` and `packages/knowledge-base/`.
- `codelogician/` is a copy of `packages/codelogician-skill/skill/`.
- `imandrax/` is generated from the same skill by `packages/codelogician-skill/scripts/gen-imandrax-skill.sh`, which replaces the frontmatter and adds a note at the top of `SKILL.md`.

Rebuild with `dune build` from the repository root.
