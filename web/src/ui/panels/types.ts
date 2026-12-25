export interface FlagSpec {
  label: string;
  sub?: string;
  on: boolean;
  /** The last instruction changed it. */
  changed: boolean;
  red?: boolean;
}

export type BitGroupColor = 'I' | 'R' | 'M' | 'S' | 'T';

export interface BitGroup {
  label: string;
  bits: number;
  width: number;
  subLabel: string;
  color: BitGroupColor;
}

/** An arrow between two cells of the memory grid. */
export interface MemoryArrow {
  from: number;
  to: number;
  label: string;
  /** The accent colour when missing. */
  color?: string;
  /** Bends to the other side, to stay apart from an arrow with the same ends. */
  otherSide?: boolean;
}

export interface OperandRow {
  key: string;
  value: string;
  hint?: string;
}

export interface DisasmItem {
  addr: number;
  text: string;
  size: number;
  bytes: number[];
  label?: string | undefined;
  /** One byte marked as data. */
  data: boolean;
}
