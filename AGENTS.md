# AGENTS.md

Guidance for AI agents working on ArchSims. Read this before touching code.

## Where things are

- Machine manuals: [doc/Neander.md](doc/Neander.md), [doc/Ahmes.md](doc/Ahmes.md), [doc/Ramses.md](doc/Ramses.md), [doc/Cesar.md](doc/Cesar.md). Read the manual of a machine before you change it. The manuals are also pages of the site; `web/tests/manuals.test.ts` checks their links and runs their examples (2026-12-25).
- [legacy/](legacy/): the original Delphi simulators by Weber and Dal Castel, kept byte for byte. Never edit them. They are the reference for behaviour.
- [oracle/](oracle/): runs the original code and records what it does. The tests of both implementations replay those records. Read [oracle/README.md](oracle/README.md) before you change a CPU, a disassembler, an assembler or the `.mem` files: it lists the few places where we differ on purpose.
- [fs/](fs/): the F# core. A change in behaviour goes to it and to the TypeScript port.
- [web/](web/): the TypeScript port and the site. `web/src/core/` and `web/src/assemblers/` import nothing from Svelte, Astro or the DOM. The site is static: no server code.
- Neander and Ahmes have no assembler on purpose: students write their machine code by hand, and meet an assembler only on Ramses and Cesar. Do not add one (decided by the owner, 2026-12-25).
- Everything is in English, also the site: it is the language of computer science (decided by the owner, 2026-12-25).
- Open work is in [GitHub issues](https://github.com/fdcastel/ArchSims/issues).

## Commits

- One logical change per commit, in Conventional Commits form: `type(scope): subject`. Scopes: `core`, `assemblers`, `ui`, `web`, `doc`, `fs`, `legacy`, `oracle`.
- Linear history: no merge commits. Rebase or fast-forward.

## Tests

- Not tested means not working. A feature or fix needs a test that fails before the change and passes after it. If you can't test something (styling, for example), say so in the commit and check it in the browser.
- No mocks. Use real CPUs, real memory, real assembler output. If the real thing is awkward to test, fix the real thing.
- Every F# test has a TypeScript equivalent. Keep it that way.
- When a test and the original simulator disagree, the original is right. An exception needs the owner's decision, a line in `oracle/README.md` and a note in the manual.

## Before you finish

All of these must pass. CI runs them too, on each push to `master` and each pull request that changes the files they cover.

- `dotnet test`
- `pnpm -C web lint` and `pnpm -C web format:check`
- `pnpm -C web check`
- `pnpm -C web test`
- `pnpm -C web test:e2e`
