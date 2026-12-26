# ArchSims web

TypeScript port of the F# core + browser front-panel UIs.

## Setup

```sh
pnpm install
```

## Scripts

- `pnpm test` — run Vitest once
- `pnpm test:watch` — Vitest watch mode
- `pnpm dev` — Astro dev server
- `pnpm build` — static build to `dist/`
- `pnpm preview` — serve the built site
- `pnpm test:e2e` — Playwright browser tests
- `pnpm check` — Astro, Svelte and TypeScript type check
- `pnpm lint` — ESLint
- `pnpm format` — Prettier write (`format:check` only checks)
- `pnpm perf` — check the size of each built page against its budget
- `pnpm og` — take the pictures of the share cards again

## Change how a panel looks

The styles are in each component. The layout of a machine on a phone is the exception: all of it is in [src/styles/phone.css](src/styles/phone.css).

CI compares the panels with the pictures in [tests-e2e/panels.spec.ts-snapshots](tests-e2e/panels.spec.ts-snapshots). When they differ, the `playwright-report` artifact of the run shows both versions and the difference.

If the change is intended, push it to a branch, take new pictures there, look at each one, and commit them with the change:

```sh
gh workflow run web.yml --ref <branch> -f update-screenshots=true
gh run download <run-id> -n panel-screenshots -D tests-e2e/panels.spec.ts-snapshots
```
