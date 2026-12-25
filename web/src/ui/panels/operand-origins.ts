import {
  CesarAddressMode,
  CesarAddressModeMask,
  CesarInstruction,
  CesarInstructionMask,
  CesarRegisterMask,
} from '../../core/cesar';

export interface OperandOrigins {
  source: number;
  target: number;
}

/**
 * The byte of a Cesar instruction that each operand comes from, where the arrow
 * to its address starts: the word with the address or the displacement if there
 * is one, or else the byte with the mode.
 */
export function operandOrigins(address: number, first: number, second: number): OperandOrigins {
  let next = address + 2;

  function origin(modeByte: number, mode: number, register: number): number {
    const indexed = mode === CesarAddressMode.Indexed || mode === CesarAddressMode.IndexedIndirect;
    const absolute = mode === CesarAddressMode.RegPostIncIndirect && register === 7;
    const immediate = mode === CesarAddressMode.RegPostInc && register === 7;
    const word = next;
    if (indexed || absolute || immediate) next += 2;
    return (indexed || absolute ? word : modeByte) & 0xffff;
  }

  // Only MOV and the instructions after it have a source.
  const hasSource = (first & CesarInstructionMask) >= CesarInstruction.Mov;
  const source = hasSource
    ? origin(
        address,
        (first << 2) & CesarAddressModeMask,
        (((first & 1) << 2) | (second >> 6)) & CesarRegisterMask,
      )
    : address;
  const target = origin(address + 1, second & CesarAddressModeMask, second & CesarRegisterMask);
  return { source, target };
}
