import { describe, expect, it } from 'vitest';
import { fmtBin8, fmtHex1, fmtHex2, fmtHex4, formatByte, parseByte } from '../src/ui/panels/format';

describe('panels/format', () => {
  it('fmtHex1 renders a single hex nibble uppercased', () => {
    expect(fmtHex1(0)).toBe('0');
    expect(fmtHex1(0xa)).toBe('A');
    expect(fmtHex1(0xff)).toBe('F');
  });

  it('fmtHex2 pads to two hex digits', () => {
    expect(fmtHex2(0)).toBe('00');
    expect(fmtHex2(0xf)).toBe('0F');
    expect(fmtHex2(0xfe)).toBe('FE');
    expect(fmtHex2(0x1ff)).toBe('FF');
  });

  it('fmtHex4 pads to four hex digits', () => {
    expect(fmtHex4(0)).toBe('0000');
    expect(fmtHex4(0x12)).toBe('0012');
    expect(fmtHex4(0xdead)).toBe('DEAD');
    expect(fmtHex4(0x1ffff)).toBe('FFFF');
  });

  it('fmtBin8 pads to 8 bits', () => {
    expect(fmtBin8(0)).toBe('00000000');
    expect(fmtBin8(0b10101010)).toBe('10101010');
    expect(fmtBin8(0xff)).toBe('11111111');
  });

  it('formatByte respects the base setting', () => {
    expect(formatByte(42, 'hex')).toBe('2A');
    expect(formatByte(42, 'dec')).toBe('042');
  });

  it('parseByte reads back every byte, in both bases', () => {
    for (const base of ['hex', 'dec'] as const) {
      for (let byte = 0; byte <= 0xff; byte += 1) {
        expect(parseByte(formatByte(byte, base), base)).toBe(byte);
      }
    }
    expect(parseByte('f', 'hex')).toBe(15);
    expect(parseByte(' ', 'dec')).toBe(0);
  });

  it('parseByte refuses what is not a byte', () => {
    for (const text of ['100', 'G', '-1', '0x1', '1 2', '1.']) {
      expect(parseByte(text, 'hex'), text).toBeNull();
    }
    for (const text of ['256', '1F', '-1', '1e1']) expect(parseByte(text, 'dec'), text).toBeNull();
  });
});
