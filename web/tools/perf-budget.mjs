// P6-05 — performance budget, enforced rather than measured once.
//
// Walks each built page in dist/, resolves every JS/CSS asset it pulls in
// (script src, stylesheet href, and modulepreload — Astro emits shared Svelte
// chunks as preloads, so counting only <script src> understates a page), gzips
// them, and fails if a page exceeds budget.
//
// Run: pnpm perf   (CI runs it after the build)

import { readFileSync, existsSync } from 'node:fs';
import { gzipSync } from 'node:zlib';
import { join, dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const root = resolve(dirname(fileURLToPath(import.meta.url)), '..');
const dist = join(root, 'dist');

const BUDGET = { js: 150 * 1024, css: 50 * 1024 };

const PAGES = [
  ['index', 'index.html'],
  ['neander', 'neander/index.html'],
  ['ahmes', 'ahmes/index.html'],
  ['ramses', 'ramses/index.html'],
  ['cesar', 'cesar/index.html'],
];

const kb = (n) => (n / 1024).toFixed(1).padStart(6) + ' KB';

/**
 * Every /_astro/* asset a page pulls in.
 *
 * Astro islands do NOT appear as <script src>. `<astro-island>` carries
 * `component-url` and `renderer-url` attributes and a tiny inline loader
 * imports them — so matching only src/href reports 0 KB of JS for a page that
 * actually ships the whole panel plus the Svelte runtime.
 *
 * Follows each JS chunk's static imports too, since a component chunk pulls in
 * shared chunks (run-loop, SourceView, …) that also cross the wire.
 */
function assetsFor(html) {
  const found = new Set();
  const re =
    /(?:src|href|component-url|renderer-url|before-hydration-url)="(\/_astro\/[^"]+\.(?:js|css))"/g;
  let m;
  while ((m = re.exec(html)) !== null) found.add(m[1]);

  // Transitively resolve `import ... from "./chunk.js"` inside the entry chunks.
  const queue = [...found];
  while (queue.length) {
    const asset = queue.pop();
    if (!asset.endsWith('.js')) continue;
    const p = join(dist, asset);
    if (!existsSync(p)) continue;
    const code = readFileSync(p, 'utf8');
    const importRe = /from"(\.\/[^"]+\.js)"|import"(\.\/[^"]+\.js)"/g;
    let im;
    while ((im = importRe.exec(code)) !== null) {
      const rel = (im[1] ?? im[2]).replace('./', '/_astro/');
      if (!found.has(rel)) {
        found.add(rel);
        queue.push(rel);
      }
    }
  }
  return [...found];
}

let failed = false;
const rows = [];

for (const [name, rel] of PAGES) {
  const file = join(dist, rel);
  if (!existsSync(file)) {
    console.error(`missing built page: ${rel} — run \`pnpm build\` first`);
    process.exit(2);
  }
  const html = readFileSync(file, 'utf8');

  let js = 0;
  let css = 0;
  for (const asset of assetsFor(html)) {
    const p = join(dist, asset);
    if (!existsSync(p)) continue;
    const size = gzipSync(readFileSync(p)).length;
    if (asset.endsWith('.js')) js += size;
    else css += size;
  }
  // Inline <style> and the document itself ship on every request too.
  const htmlSize = gzipSync(Buffer.from(html)).length;

  const over = [];
  if (js > BUDGET.js) over.push(`JS ${kb(js)} > ${kb(BUDGET.js)}`);
  if (css > BUDGET.css) over.push(`CSS ${kb(css)} > ${kb(BUDGET.css)}`);
  if (over.length) failed = true;

  rows.push({ name, js, css, htmlSize, over });
}

console.log('Per-page transfer size, gzipped (budget: JS 150 KB, CSS 50 KB)\n');
for (const r of rows) {
  const status = r.over.length ? 'OVER' : ' ok ';
  console.log(
    `  [${status}] ${r.name.padEnd(8)} JS ${kb(r.js)}   CSS ${kb(r.css)}   HTML ${kb(r.htmlSize)}`,
  );
  for (const o of r.over) console.log(`           ${o}`);
}

if (failed) {
  console.error('\nperf budget exceeded');
  process.exit(1);
}
console.log('\nall pages within budget');
