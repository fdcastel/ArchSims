import { describe, expect, it } from 'vitest';
import { programFromHash, programToHash } from '../src/stores/link';
import { SAMPLES_BY_MACHINE } from '../src/samples';

describe('a program in a link', () => {
  const samples = Object.values(SAMPLES_BY_MACHINE).flat();
  const sources = samples.flatMap((sample) => sample.sourceText ?? []);
  sources.push('', '; Olá, ação ✓\r\n\tHLT', Array(5000).fill('  NOP ; x').join('\n'));

  it('comes back the same', async () => {
    expect(sources.length).toBeGreaterThan(5);
    for (const source of sources) {
      const hash = await programToHash(source);
      expect(hash).toMatch(/^#p=[A-Za-z0-9_-]+$/); // nothing that a chat or e-mail would change
      expect(await programFromHash(hash)).toBe(source);
    }
  });

  it('a link made today opens in every later version', async () => {
    expect(await programFromHash('#p=U1DwcQlScFRQNudSUPDwCQEA')).toBe('  LDR A #7\n  HLT');
  });

  it('other fragments hold no program', async () => {
    expect(await programFromHash('')).toBeNull();
    expect(await programFromHash('#instructions')).toBeNull();
  });

  it('a damaged link is an error', async () => {
    const hash = await programToHash(sources[0]!);
    for (const damaged of [hash.slice(0, -10), '#p=', '#p=%%%', '#p=AAAA']) {
      await expect(programFromHash(damaged), damaged).rejects.toThrow();
    }
  });
});
