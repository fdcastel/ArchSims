import { AhmesInstruction } from '@/core/ahmes';
import { memoryImage } from './image';
import type { Sample } from './types';

const { Lda, Sta, Add, Sub, Shr, Shl, Ror, Rol, Jnc, Jnz, Hlt } = AhmesInstruction;

export const ahmesSamples: Sample[] = [
  {
    id: 'ahmes-subshift',
    name: 'SUB + SHR + ROR',
    description: '80 − 30 = 50, then shift and rotate through carry.',
    machine: 'ahmes',
    ...memoryImage(
      // prettier-ignore
      [
        /* 00 */ Lda, 0x80,
        /* 02 */ Sub, 0x81, // 50, with no borrow
        /* 04 */ Sta, 0x82,
        /* 06 */ Shr, // bit 0 goes to C
        /* 07 */ Ror, // C comes in as bit 7
        /* 08 */ Sta, 0x83,
        /* 0A */ Hlt,
      ],
      { 0x80: 80, 0x81: 30, 0x82: 0, 0x83: 0 },
    ),
  },
  {
    id: 'ahmes-add16',
    name: '16-bit addition',
    description:
      '500 (at 0x80) + 600 (at 0x82), stored at 0x84. Each number takes two bytes, and C carries from the low ones to the high ones.',
    machine: 'ahmes',
    ...memoryImage(
      // prettier-ignore
      [
        /* 00 */ Lda, 0x81, // the low bytes
        /* 02 */ Add, 0x83,
        /* 04 */ Sta, 0x85,
        /* 06 */ Lda, 0x86, // 0, and LDA keeps C
        /* 08 */ Rol, // C comes in as bit 0: AC = 0 or 1
        /* 09 */ Add, 0x80, // the high bytes
        /* 0B */ Add, 0x82,
        /* 0D */ Sta, 0x84,
        /* 0F */ Hlt,
      ],
      { 0x80: 0x01, 0x81: 0xf4, 0x82: 0x02, 0x83: 0x58, 0x84: 0, 0x85: 0, 0x86: 0 },
    ),
  },
  {
    id: 'ahmes-multiply',
    name: 'Multiply by shifting',
    description:
      '13 (at 0x80) × 11 (at 0x81), stored at 0x82. As on paper, but in binary: one step for each bit of 11, not 11 additions.',
    machine: 'ahmes',
    ...memoryImage(
      // prettier-ignore
      [
        /* 00 */ Lda, 0x80, // a = 13
        /* 02 */ Sta, 0x83,
        /* 04 */ Lda, 0x81, // b = 11
        /* 06 */ Sta, 0x84,
        /* 08 */ Lda, 0x85, // result = 0
        /* 0A */ Sta, 0x82,
        /* 0C */ Lda, 0x84, // take the last bit of b
        /* 0E */ Shr,
        /* 0F */ Sta, 0x84,
        /* 11 */ Jnc, 0x19, // if it is 1,
        /* 13 */ Lda, 0x82, //   result = result + a
        /* 15 */ Add, 0x83,
        /* 17 */ Sta, 0x82,
        /* 19 */ Lda, 0x83, // a = a × 2
        /* 1B */ Shl,
        /* 1C */ Sta, 0x83,
        /* 1E */ Lda, 0x84, // while b still has a bit
        /* 20 */ Jnz, 0x0c,
        /* 22 */ Hlt,
      ],
      { 0x80: 13, 0x81: 11, 0x82: 0, 0x83: 0, 0x84: 0, 0x85: 0 },
    ),
  },
];
