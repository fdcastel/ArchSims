# AGENTS.md

Guidance for AI agents working on ArchSims. Read this before touching code.

## Where things are

- Machine manuals: [doc/Neander.md](doc/Neander.md), [doc/Ahmes.md](doc/Ahmes.md), [doc/Ramses.md](doc/Ramses.md), [doc/Cesar.md](doc/Cesar.md). Read the manual of a machine before you change it.
- [fs/](fs/): the F# core. It is the semantic reference for the TypeScript port, so a change in behaviour goes to both.
- [web/](web/): the TypeScript port and the site. `web/src/core/` and `web/src/assemblers/` import nothing from Svelte, Astro or the DOM. The site is static: no server code.
- Open work is in [GitHub issues](https://github.com/fdcastel/ArchSims/issues).

## Commits

- One logical change per commit, in Conventional Commits form: `type(scope): subject`. Scopes: `core`, `assemblers`, `ui`, `web`, `doc`, `fs`.
- Linear history: no merge commits. Rebase or fast-forward.

## Tests

- Not tested means not working. A feature or fix needs a test that fails before the change and passes after it. If you can't test something (styling, for example), say so in the commit and check it in the browser.
- No mocks. Use real CPUs, real memory, real assembler output. If the real thing is awkward to test, fix the real thing.
- Every F# test has a TypeScript equivalent. Keep it that way.

## Before you finish

All of these must pass. CI runs them too, on every push to `master` and every pull request.

- `dotnet test`
- `pnpm -C web lint` and `pnpm -C web format:check`
- `pnpm -C web check`
- `pnpm -C web test`
- `pnpm -C web test:e2e`
