/**
 * The `.mem` files of the original simulators: 0x03, a signature of three
 * letters, and then the memory.
 */
export type MemFileKind = 'neander' | 'ahmes' | 'ramses' | 'cesar';

interface MemFileSpec {
  signature: string;
  /** Signatures of simpler machines, whose programs also load here. */
  alsoReads: readonly string[];
  cells: number;
  /** Bytes for each cell. On the 8-bit machines a zero follows each one. */
  cellSize: 1 | 2;
}

const SPECS: Readonly<Record<MemFileKind, MemFileSpec>> = {
  neander: { signature: 'NDR', alsoReads: [], cells: 256, cellSize: 2 },
  ahmes: { signature: 'AHM', alsoReads: ['NDR'], cells: 256, cellSize: 2 },
  ramses: { signature: 'RMS', alsoReads: ['NDR'], cells: 256, cellSize: 2 },
  cesar: { signature: 'C16', alsoReads: [], cells: 65536, cellSize: 1 },
};

const HEADER_PREFIX = 0x03;
const HEADER_LENGTH = 4;

export function writeMemFile(kind: MemFileKind, data: Uint8Array): Uint8Array<ArrayBuffer> {
  const { signature, cells, cellSize } = SPECS[kind];
  if (data.length !== cells) {
    throw new Error(`Invalid memory for ${kind}: expected ${cells} bytes, got ${data.length}`);
  }
  const file = new Uint8Array(HEADER_LENGTH + cells * cellSize);
  file[0] = HEADER_PREFIX;
  for (let i = 0; i < signature.length; i++) file[1 + i] = signature.charCodeAt(i);
  data.forEach((byte, i) => (file[HEADER_LENGTH + i * cellSize] = byte));
  return file;
}

export function readMemFile(kind: MemFileKind, file: Uint8Array): Uint8Array {
  const { signature, alsoReads, cells, cellSize } = SPECS[kind];
  const found = String.fromCharCode(...file.subarray(1, HEADER_LENGTH));
  if (file[0] !== HEADER_PREFIX || ![signature, ...alsoReads].includes(found)) {
    throw new Error(`Not a .mem file for ${kind}: it does not start with 0x03 and "${signature}"`);
  }

  const body = file.subarray(HEADER_LENGTH);
  // ArchSims used to save the 8-bit machines without the zeros.
  const step = body.length === cells ? 1 : cellSize;
  // The original Cesar leaves the last cell out.
  const shortest = kind === 'cesar' ? cells - 1 : cells * step;
  if (body.length < shortest) {
    throw new Error(
      `Incomplete .mem file: expected ${HEADER_LENGTH + shortest} bytes, got ${file.length}`,
    );
  }
  return Uint8Array.from({ length: cells }, (_, i) => body[i * step] ?? 0);
}
