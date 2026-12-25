import { programFromSource } from '@/assemblers/program';
import { assembleProgram } from '@/assemblers/ramses';
import { ramsesDisassembleInstruction } from '@/core/ramses';
import type { Sample } from './types';

const program = (source: string) =>
  programFromSource(source, assembleProgram, ramsesDisassembleInstruction);

export const ramsesSamples: Sample[] = [
  {
    id: 'ramses-bitshift',
    name: 'BitShift.Ramses',
    description: 'Shift 0x80 right in RA, RB, then RX.',
    machine: 'ramses',
    // The same as Samples/BitShift.Ramses.txt.
    ...program(`:StartRA
	LDR A #128
:RepeatRA
	SHR A
	JZ :StartRB
	JMP :RepeatRA
:StartRB
	LDR B #128
:RepeatRB
	SHR B
	JZ :StartRX
	JMP :RepeatRB
:StartRX
	LDR X #128
:RepeatRX
	SHR X
	JZ :Finish
	JMP :RepeatRX

:Finish
	HLT`),
  },
  {
    id: 'ramses-list',
    name: 'Sum of a list',
    description:
      'Sum the 5 bytes of a list with the index register. On Neander the program must change its own code for this.',
    machine: 'ramses',
    ...program(`; Sums a list, last to first
	LDR A #0
	LDR X #5
:Next
; X = 4, 3, 2, 1, 0, then -1
	SUB X #1
	JN :End
; The byte at :List + X
	ADD A :List,X
	JMP :Next
:End
	STR A :Sum
	HLT

@128
:Sum
	0
:List
	3
	1
	4
	1
	5`),
  },
  {
    id: 'ramses-subroutine',
    name: 'Subroutine',
    description:
      '3 × 4 + 5 × 6, with one routine that multiplies. JSR writes the return address into the first byte of the routine.',
    machine: 'ramses',
    ...program(`; Sum = 3 x 4 + 5 x 6
	LDR A #3
	LDR B #4
	JSR :Multiply
	STR X :Sum
	LDR A #5
	LDR B #6
	JSR :Multiply
	ADD X :Sum
	STR X :Sum
	HLT

; X = A x B. JSR writes the
; return address over the 0
:Multiply
	0
	STR A :Factor
	LDR X #0
:Again
	ADD X :Factor
	SUB B #1
	JZ :Return
	JMP :Again
:Return
	JMP :Multiply,I

@128
:Sum
	0
:Factor
	0`),
  },
];
