import { NeanderInstruction } from '@/core/neander';
import { memoryImage } from './image';
import type { Sample } from './types';

const { Lda, Sta, Add, Jmp, Jz, Hlt } = NeanderInstruction;

export const neanderSamples: Sample[] = [
  {
    id: 'neander-sum',
    name: 'Sum of memory',
    description: 'Sum 4 bytes at 0x80..0x83, store at 0x84.',
    machine: 'neander',
    ...memoryImage(
      // prettier-ignore
      [
        /* 00 */ Lda, 0x80,
        /* 02 */ Add, 0x81,
        /* 04 */ Add, 0x82,
        /* 06 */ Add, 0x83,
        /* 08 */ Sta, 0x84,
        /* 0A */ Hlt,
      ],
      { 0x80: 2, 0x81: 4, 0x82: 8, 0x83: 16, 0x84: 0 },
    ),
  },
  {
    id: 'neander-multiply',
    name: 'Multiply',
    description:
      '7 (at 0x80) × 6 (at 0x81), stored at 0x82. There is no instruction for it, so a loop adds 7 six times.',
    machine: 'neander',
    ...memoryImage(
      // prettier-ignore
      [
        /* 00 */ Lda, 0x81, // count = 6
        /* 02 */ Sta, 0x83,
        /* 04 */ Lda, 0x85, // result = 0
        /* 06 */ Sta, 0x82,
        /* 08 */ Lda, 0x83, // until count is 0
        /* 0A */ Jz, 0x18,
        /* 0C */ Add, 0x84, //   count = count - 1
        /* 0E */ Sta, 0x83,
        /* 10 */ Lda, 0x82, //   result = result + 7
        /* 12 */ Add, 0x80,
        /* 14 */ Sta, 0x82,
        /* 16 */ Jmp, 0x08,
        /* 18 */ Hlt,
      ],
      { 0x80: 7, 0x81: 6, 0x82: 0, 0x83: 0, 0x84: 0xff, 0x85: 0 },
    ),
  },
  {
    id: 'neander-list',
    name: 'Sum of a list',
    description:
      'Sum the 5 bytes from 0x90 on, store at 0x80. To reach the next one, the program changes its own ADD: watch the byte at 0x0F.',
    machine: 'neander',
    ...memoryImage(
      // prettier-ignore
      [
        /* 00 */ Lda, 0x82, // the ADD starts at the first byte of the list
        /* 02 */ Sta, 0x0f,
        /* 04 */ Lda, 0x83, // count = 5
        /* 06 */ Sta, 0x81,
        /* 08 */ Lda, 0x86, // sum = 0
        /* 0A */ Sta, 0x80,
        /* 0C */ Lda, 0x80, // sum = sum + a byte of the list
        /* 0E */ Add, 0x90,
        /* 10 */ Sta, 0x80,
        /* 12 */ Lda, 0x0f, // the ADD goes to the next byte
        /* 14 */ Add, 0x84,
        /* 16 */ Sta, 0x0f,
        /* 18 */ Lda, 0x81, // count = count - 1
        /* 1A */ Add, 0x85,
        /* 1C */ Sta, 0x81,
        /* 1E */ Jz, 0x22, // until count is 0
        /* 20 */ Jmp, 0x0c,
        /* 22 */ Hlt,
      ],
      {
        ...{ 0x80: 0, 0x81: 0, 0x82: 0x90, 0x83: 5, 0x84: 1, 0x85: 0xff, 0x86: 0 },
        ...{ 0x90: 3, 0x91: 1, 0x92: 4, 0x93: 1, 0x94: 5 },
      },
    ),
  },
];
