# Deploying ArchSims to Cloudflare Pages

Instructions for whoever (or whatever) performs the deployment. The repository
side is finished — this covers only the Cloudflare account configuration, which
cannot live in the repo.

**Canonical production URL:** `https://archsims.dalcastel.com`

---

## What is being deployed

A **fully static** site. `pnpm build` emits plain HTML/CSS/JS into `web/dist/`.
There is no adapter, no Pages Functions, no worker entrypoint, no server, and no
database. If a deployment produces `_worker.js`, `_routes.json` or a `functions/`
directory, something is wrong — CI has a step that fails the build if any of
those appear.

Do **not** add `@astrojs/cloudflare`. It is an SSR adapter and was deliberately
removed (see P6-01 in [WEB_UI_PLAN.md](WEB_UI_PLAN.md)).

---

## 1. Create the Pages project

Connect the GitHub repository `fdcastel/ArchSims` to a new Cloudflare Pages
project.

| Setting | Value |
|---|---|
| Production branch | `master` |
| Framework preset | None / Astro (either works — the explicit settings below win) |
| **Root directory** | `web` |
| **Build command** | `pnpm build` |
| **Build output directory** | `dist` |

The root directory matters: the site lives in `web/`, not at the repository
root. There is no `package.json` at the top level.

> **Check this in the first build log.** Cloudflare's "build output directory"
> is interpreted relative to the root directory, so `dist` is correct when root
> is `web`. If the build reports that it cannot find the output, try `web/dist`
> — the semantics have differed between build image versions.

## 2. Environment variables

Set these on the **Production** environment:

| Variable | Value | Why |
|---|---|---|
| `SITE_URL` | `https://archsims.dalcastel.com` | Canonical links and `og:image` URLs are built from it. Social scrapers ignore relative image paths, so leaving it unset produces share cards pointing at the wrong host. |
| `NODE_VERSION` | `22` | Matches CI. |

Leave `SITE_URL` **unset on the Preview environment** — preview builds then fall
back to the harmless default in `astro.config.mjs`, instead of every branch
preview claiming to be the canonical site.

### If the build fails on `pnpm install`

`web/package.json` declares `"packageManager": "pnpm@10.33.0"` and the lockfile
is `lockfileVersion: 9.0`. If Cloudflare's build image ships an older pnpm and
does not honour the `packageManager` field, the install will fail on a lockfile
version mismatch. Fix by adding:

| Variable | Value |
|---|---|
| `PNPM_VERSION` | `10.33.0` |

## 3. Custom domains

Add **both** to the Pages project:

- `archsims.dalcastel.com` — canonical
- `archsims.dalcastel.com.br` — redirects (below)

Both zones are already on Cloudflare, so DNS records are created automatically
and certificates issue without extra work.

## 4. Redirect `.com.br` to `.com`

The two domains must not both serve content — that is duplicate content, and
`og:url` can only name one host. Create a **Redirect Rule** on the
`dalcastel.com.br` zone (Rules → Redirect Rules → Create):

| Field | Value |
|---|---|
| When incoming requests match | `hostname` equals `archsims.dalcastel.com.br` |
| Type | Static |
| URL | `https://archsims.dalcastel.com` |
| Status code | `301` |
| Preserve query string | Yes |
| Preserve path | Yes |

This cannot be expressed in the repository: Pages `_redirects` matches on path,
not on hostname.

---

## 5. Verify after the first deploy

Run through all of these. Items 4 and 5 are the ones that cannot be checked
locally, which is precisely why they are listed.

1. **Pages load.** `/`, `/neander`, `/ahmes`, `/ramses`, `/cesar`, and
   `/manuals/neander` all return 200 and render a front panel.
2. **Unknown paths 404.** `https://archsims.dalcastel.com/no-such-page` must
   return HTTP **404** and show the "NO SUCH ADDRESS" page — *not* the landing
   page with a 200. (Serving `index.html` for unknown paths was a real bug found
   during P6-01; a custom `404.astro` fixes it, but confirm the host honours it.)
3. **Favicon** appears in the browser tab (the amber diamond mark).
4. **Share-card metadata carries the right host.** View source on `/cesar` and
   confirm `og:image` and `og:url` begin with `https://archsims.dalcastel.com`.
   If they say `archsims.pages.dev`, `SITE_URL` was not set — fix it and
   redeploy.
5. **The card actually renders.** Paste `https://archsims.dalcastel.com/cesar`
   into Slack, Discord or WhatsApp. You should get a large preview showing the
   Cesar front panel. This is the one check that is impossible locally, because
   scrapers need a public URL.
6. **Redirect works.** `curl -I https://archsims.dalcastel.com.br/ramses` must
   return `301` with `location: https://archsims.dalcastel.com/ramses` — note the
   path is preserved.
7. **Nothing dynamic shipped.** The deployment should report no Functions.

---

## Notes

- **Deploys are not gated on CI.** With Cloudflare's Git integration, GitHub
  Actions and Cloudflare builds run independently on the same push, so a commit
  that fails CI still deploys. If that matters, replace the Git integration with
  a GitHub Actions workflow using `cloudflare/wrangler-action` and a `needs:`
  dependency on the existing `test` job.
- **Regenerating share cards.** They are captured from the live front panels, not
  drawn by hand. After a visual change run `pnpm -C web og`, which rewrites
  `web/public/og/*.png`; commit the result.
- **Manual deploy**, if ever needed:
  `SITE_URL=https://archsims.dalcastel.com pnpm -C web build && pnpm -C web dlx wrangler pages deploy dist`
