import { existsSync, readFileSync } from 'node:fs';
import { describe, expect, it } from 'vitest';

// The manuals in doc/ are also pages of the site, at /manuals/<name>. A link
// that is relative to doc/ works on GitHub, but leads nowhere on the site.
const root = new URL('../../', import.meta.url);
const REPOSITORY = 'https://github.com/fdcastel/ArchSims/';

describe.each(['Neander', 'Ahmes', 'Ramses', 'Cesar'])('the manual of %s', (name) => {
  const text = readFileSync(new URL(`doc/${name}.md`, root), 'utf8');
  const targets = [...text.matchAll(/\]\(([^)\s]+)\)/g)].map((match) => match[1]!);

  it('links with whole addresses, which work on GitHub and on the site', () => {
    expect(targets.length).toBeGreaterThan(0);
    expect(targets.filter((target) => !/^(https:\/\/|#)/.test(target))).toEqual([]);
  });

  it('links to files that exist', () => {
    const files = targets
      .filter((target) => target.startsWith(REPOSITORY))
      .map((target) => /^(?:blob|tree)\/master\/([^#]+)/.exec(target.slice(REPOSITORY.length)))
      .flatMap((match) => (match ? [match[1]!] : []));
    expect(files.length).toBeGreaterThan(0);
    expect(files.filter((file) => !existsSync(new URL(file, root)))).toEqual([]);
  });
});
