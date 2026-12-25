import { describe, expect, it } from 'vitest';
import { packImage, unpackImage } from '../src/stores/image';
import { imageFromHash, imageToHash, programFromHash, programToHash } from '../src/stores/link';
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

describe('a memory image in a link', () => {
  const every = Array.from({ length: 256 }, (_, i) => i);
  const images = [
    ...[...SAMPLES_BY_MACHINE.neander, ...SAMPLES_BY_MACHINE.ahmes].map(({ bytes, data }) => ({
      bytes: Uint8Array.from({ length: 256 }, (_, i) => bytes[i] ?? 0),
      data: [...(data ?? [])],
    })),
    { bytes: new Uint8Array(256), data: [] },
    { bytes: Uint8Array.from(every, (i) => i * 167), data: every.filter((i) => i % 3 === 0) },
    { bytes: Uint8Array.from(every), data: every },
  ];

  it('comes back the same, with the data marks', async () => {
    for (const image of images) {
      const hash = await imageToHash(packImage(image));
      expect(hash).toMatch(/^#m=[A-Za-z0-9_-]+$/);
      expect(hash.length).toBeLessThan(500); // a chat keeps it in one piece
      expect(unpackImage((await imageFromHash(hash))!, 256)).toEqual(image);
    }
  });

  it('a link made today opens in every later version', async () => {
    const { bytes, data } = unpackImage((await imageFromHash('#m=U2j4wDCQgH1AbccEjGh8AA'))!, 256);
    expect([...bytes.subarray(0, 4), bytes[0x80]]).toEqual([0x20, 0x80, 0xf0, 0, 7]);
    expect(data).toEqual([0x80]);
  });

  it('is not a program with source text, and the other way around', async () => {
    expect(await imageFromHash(await programToHash('HLT'))).toBeNull();
    expect(await programFromHash(await imageToHash(packImage(images[0]!)))).toBeNull();
  });

  it('a damaged link is an error', async () => {
    const hash = await imageToHash(packImage(images[0]!));
    await expect(imageFromHash(hash.slice(0, -8))).rejects.toThrow();
    const short = await imageFromHash(await imageToHash(new Uint8Array(100)));
    expect(() => unpackImage(short!, 256)).toThrow();
  });
});
