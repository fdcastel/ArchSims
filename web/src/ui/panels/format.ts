import type { Base } from '../../stores/tweaks';

export function fmtHex(value: number, digits: number): string {
  return value.toString(16).toUpperCase().padStart(digits, '0');
}

export function fmtHex1(value: number): string {
  return fmtHex(value & 0xf, 1);
}

export function fmtHex2(value: number): string {
  return fmtHex(value & 0xff, 2);
}

export function fmtHex4(value: number): string {
  return fmtHex(value & 0xffff, 4);
}

export function fmtBin8(value: number): string {
  return (value & 0xff).toString(2).padStart(8, '0');
}

export function formatByte(value: number, base: Base): string {
  return base === 'hex' ? fmtHex2(value) : String(value & 0xff).padStart(3, '0');
}
