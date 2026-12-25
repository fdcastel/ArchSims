export interface FlagSpec {
  label: string;
  sub?: string;
  on: boolean;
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

export interface OperandRow {
  key: string;
  value: string;
  hint?: string;
}

export interface DisasmItem {
  addr: number;
  text: string;
  size: number;
  bytes?: number[];
  label?: string;
}

export interface Counter {
  label: string;
  value: number | string;
  dim?: boolean;
  digits?: number;
}

export interface SpeedOption {
  label: string;
  hz: number;
}
