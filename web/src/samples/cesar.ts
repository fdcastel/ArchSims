import { assembleProgram } from '@/assemblers/cesar';
import { programFromSource } from '@/assemblers/program';
import { CesarDisplayMemoryAddress, cesarDisassembleInstruction } from '@/core/cesar';
import type { Sample } from './types';

const program = (source: string) =>
  programFromSource(source, assembleProgram, cesarDisassembleInstruction);

// One MOV for each character, so that each step lights one cell of the display.
const hello = [...'HELLO, CESAR!'].map(
  (character, i) =>
    `\tMOV #${character.charCodeAt(0)}, ${CesarDisplayMemoryAddress + i} ; '${character}'\n`,
);

export const cesarSamples: Sample[] = [
  {
    id: 'cesar-bitshift',
    name: 'BitShift.Cesar',
    description: 'Rotate carry across registers via self-modifying INC.',
    machine: 'cesar',
    // The same as Samples/BitShift.Cesar.txt.
    ...program(`:Start
	MOV #32768, R0
:Loop
	ROR R0
	BNE :Loop

	ROR R1           ; Advances carry to next register
	INC 4            ; self-modifying code
	INC 8

	BR :Loop
@32774
	HLT
`),
  },
  {
    id: 'cesar-hello',
    name: 'Hello.Cesar',
    description: 'Write "HELLO, CESAR!" to the display strip.',
    machine: 'cesar',
    ...program(`:Hello\n${hello.join('')}:Halt\n\tHLT\n`),
  },
  {
    id: 'cesar-list',
    name: 'Sum of a list',
    description:
      'Sum 5 words. (R1)+ reads a word and goes to the next one, and SOB counts: the loop has only two instructions.',
    machine: 'cesar',
    ...program(`; Sums a list of 5 words
; R1 points to the list, R2 counts
	MOV #:List, R1
	MOV #5, R2
	CLR R0
:Next
; Adds a word. R1 goes to the next
	ADD (R1)+, R0
; Takes 1 from R2, until it is 0
	SOB R2, :Next
	MOV R0, :Sum
	HLT

@128
; Above 255, a number has two bytes
:List
	1000
	2000
	3000
	4000
	5000
:Sum
	0
	0`),
  },
  {
    id: 'cesar-factorial',
    name: 'Factorial',
    description:
      '5! by recursion. Each call keeps its number and its return address on the stack: watch it grow and shrink.',
    machine: 'cesar',
    ...program(`; R1 = 5!
; The stack grows down from 1024
	MOV #1024, R6
	MOV #5, R0
	JSR R5, :Factorial
	HLT

; R1 = R0!
:Factorial
	TST R0
	BNE :Smaller
; 0! = 1
	MOV #1, R1
	RTS R5
:Smaller
; Keeps R0 on the stack
	MOV R0, -(R6)
	DEC R0
	JSR R5, :Factorial
	MOV (R6)+, R0
; R1 = R1 x R0
	MOV R1, R2
	CLR R1
	MOV R0, R3
:Again
	ADD R2, R1
	SOB R3, :Again
	RTS R5`),
  },
  {
    id: 'cesar-keyboard',
    name: 'Keyboard',
    description:
      'Shows on the display the keys that you send with the KEYBOARD panel. Press RUN first. A full stop ends it.',
    machine: 'cesar',
    ...program(`; Shows the keys on the display
; The start of the display
	MOV #65500, R1
:Wait
; 65498 is 0 until there is a key
	TST 65498
	BEQ :Wait
	MOV 65499, R0
; Ready for the next key
	CLR 65498
; A full stop ends the program
	CMP R0, #46
	BEQ :End
	MOV R0, (R1)
; R1 is 0 after the last character
	INC R1
	BNE :Wait
:End
	HLT`),
  },
];
