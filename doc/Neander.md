# Neander — Architecture Manual

## 1. Overview

Neander is the simplest member of the UFRGS family of didactic machines (Neander → Ahmes → Ramses → Cesar). It is the minimum viable computer: one accumulator, one program counter, one addressing mode, eleven instructions, two status flags. Everything is 8-bit; memory is 256 bytes. The whole machine state fits in about a dozen values.

This simplicity is the point. Neander is meant to be the first computer a student ever sees the inside of — and the architecture rewards a UI that shows every register, every flag, and every byte of memory simultaneously on one screen.

Source of truth: [fs/ArchSims.Core/Neander.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Neander.fs), [fs/ArchSims.Core/Memory.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Memory.fs). The web version runs their TypeScript port, [web/src/core/neander.ts](https://github.com/fdcastel/ArchSims/blob/master/web/src/core/neander.ts).

Neander has no assembler, on purpose: you write the machine code by hand, and meet an assembler only on Ramses and Cesar. In the web version you type the bytes into the memory grid (see §7). The command-line runner does not run Neander ([Main.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.CmdLine/Main.fs) answers `Not implemented: Neander`); the F# module is used through its tests ([NeanderTests.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core.Tests/NeanderTests.fs)).

## 2. Programmer's Model

### 2.1 Registers

| Register | Width  | Role                                      |
| -------- | ------ | ----------------------------------------- |
| `AC`     | 8 bits | Accumulator — the only data register      |
| `PC`     | 8 bits | Program Counter — wraps 0xFF → 0x00       |

All data moves through `AC`. There are no index registers, no general registers, no stack.

### 2.2 Instruction Register (IR)

Two bytes:

- `OpCode` — the instruction byte just fetched,
- `OperandAddress` — the operand byte (`0` if the instruction takes no operand).

The IR is programmer-visible in the core types (`InstructionRegister` in [Neander.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Neander.fs)) and is the single best widget to show "what just executed": after a step, it holds the instruction that ran.

### 2.3 Flags

| Flag       | Set by                                  | Reset value |
| ---------- | --------------------------------------- | ----------- |
| `Negative` | result > 0x7F (i.e. bit 7 = 1)          | `false`     |
| `Zero`     | result = 0                              | **`true`**  |
| `Halted`   | `HLT` just executed                     | `false`     |

`N` and `Z` are updated by every instruction that writes `AC`: `LDA`, `ADD`, `OR`, `AND`, `NOT`. `STA`, `JMP`, `JN`, `JZ`, `NOP`, `HLT` leave them alone. There is no carry flag in Neander — `ADD` wraps around modulo 256 silently. The distinction between "no carry at all" and Ramses's `C` flag is a useful teaching moment.

`Zero` starts set because the initial accumulator value is 0, which *is* zero. UIs should reflect that — the zero lamp comes on at reset.

### 2.4 Memory

- Flat, byte-addressable, 256 bytes (addresses 0x00..0xFF).
- No memory-mapped I/O and no stack.
- `PC` is 8-bit; incrementing past 0xFF wraps to 0x00 ([NeanderTests.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core.Tests/NeanderTests.fs)).

The memory type in [Memory.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Memory.fs) also keeps `ReadCount` and `WriteCount`, the totals since the last reset. The web version shows them as READS and WRITES.

## 3. Instruction Set

All instructions are one or two bytes. The high nibble of the first byte (the "opcode") identifies the instruction, and the low nibble is ignored: `0x3_` is always `ADD`. Neander does not use sub-opcode bits, address-mode bits, or register-selection bits.

### 3.1 Instruction table

| Mnemonic | Opcode (hex) | Bytes | Operand? | Writes | Flags affected | Effect |
| -------- | ------------ | ----- | -------- | ------ | -------------- | ------ |
| `NOP`    | `0x00`       | 1     | no       | —      | —              | Do nothing |
| `STA a`  | `0x10`       | 2     | yes      | MEM    | —              | `MEM[a] ← AC` |
| `LDA a`  | `0x20`       | 2     | yes      | AC     | N, Z           | `AC ← MEM[a]` |
| `ADD a`  | `0x30`       | 2     | yes      | AC     | N, Z           | `AC ← AC + MEM[a]` (mod 256) |
| `OR  a`  | `0x40`       | 2     | yes      | AC     | N, Z           | `AC ← AC OR MEM[a]` |
| `AND a`  | `0x50`       | 2     | yes      | AC     | N, Z           | `AC ← AC AND MEM[a]` |
| `NOT`    | `0x60`       | 1     | no       | AC     | N, Z           | `AC ← NOT AC` |
| `JMP a`  | `0x80`       | 2     | yes      | PC     | —              | `PC ← a` |
| `JN  a`  | `0x90`       | 2     | yes      | PC     | —              | If `N=1`, `PC ← a` |
| `JZ  a`  | `0xA0`       | 2     | yes      | PC     | —              | If `Z=1`, `PC ← a` |
| `HLT`    | `0xF0`       | 1     | no       | —      | Halted         | Stops the CPU |

(The gaps 0x70, 0xB0..0xE0 are reserved — Ahmes fills several of them with arithmetic and extended-conditional-jump extensions.)

Only the high nibble is decoded, as in the original simulator: `0x2F` runs `LDA`. The high nibbles in the gaps do nothing and take one byte, like `NOP`.

### 3.2 Addressing

There is exactly **one** addressing mode: **direct**. The operand byte is the address. No indirect, no immediate, no indexed, no relative. Immediate values are achieved by storing the constant in memory as data and using `LDA` to pull it into `AC`.

This is the second-biggest teaching point after flags: moving from Neander to Ramses (four addressing modes) or Cesar (eight) is mostly a story of "the operand no longer literally *is* the address".

## 4. Execution Cycle

`Step cpu` ([Neander.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Neander.fs)) performs `Fetch` then `Execute`. There are no interrupts, no cycle timings, no pipeline — one instruction per step.

**Fetch**:

1. Read byte at `PC`, store in `IR.OpCode`, increment `PC`.
2. If the instruction takes an operand (`STA`, `LDA`, `ADD`, `OR`, `AND`, `JMP`, `JN`, `JZ`), read another byte, store in `IR.OperandAddress`, increment `PC`. Otherwise `IR.OperandAddress ← 0`.

**Execute**:

1. Match on the opcode.
2. Perform the operation — read one more byte from `MEM[IR.OperandAddress]` for the ALU/load instructions, write `AC` for `STA`, or update `PC` for the jumps.
3. For every instruction that writes `AC`, call `writeAccumulator`, which also updates `N` and `Z`.
4. Set `Halted` iff the instruction was `HLT`.

Note: `Halted` is **cleared** by the next executed instruction (the last line of `Execute`). It indicates "the instruction just completed was `HLT`", not "the CPU is in a halted state forever". Running past an `HLT` drops the flag again. UI implication: treat `Halted` as a just-stopped signal; the debugger is what ends a run (`DebuggerRun` in [Debugger.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Debugger.fs)). The web version turns STEP and RUN off after `HLT`, until RESET.

## 5. Memory Access Cost per Instruction

Useful for a UI that shows memory-bus activity:

| Instruction class            | Reads per step | Writes per step |
| ---------------------------- | -------------- | --------------- |
| `NOP`, `HLT`                 | 1              | 0               |
| `NOT`                        | 1              | 0               |
| `JMP`, `JN` (taken/not), `JZ`| 2              | 0               |
| `LDA`, `ADD`, `OR`, `AND`    | 3              | 0               |
| `STA`                        | 2              | 1               |

These counts are visible in the test assertions ([NeanderTests.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core.Tests/NeanderTests.fs)) and can feed a "bus traffic" indicator.

## 6. Programming Notes

- **No immediate mode.** Constants must live somewhere in memory. A typical convention is to put data at the high end (e.g., 0xF0..0xFF) and code at the low end.
- **No carry.** `ADD` of `0xFF + 0x01` yields `0x00` with `Z=1` and no other trace. Multi-byte arithmetic is not possible without extending the ISA (Ahmes adds `C` and `SUB`).
- **Conditional jumps are absolute.** `JN 128` means "jump to address 128 if negative", regardless of where the `JN` itself lives. There are no relative branches.
- **Subroutines do not exist.** `JMP` is the only way to transfer control. A teaching exercise often compared against is Ramses's `JSR` — Neander shows why that was added.
- **Unused opcodes are silent.** Bytes like `0x70` (which Ahmes and Ramses use for `SUB`) are executed as `NOP`. A curious student can discover the reserved range by running garbage bytes.

## 7. Small Example Programs

Neander has no assembler, so the examples are bytes to enter by hand. In the web version, press NEW under the DISASSEMBLY list and type them: `20`, Enter, `10`, Enter, and so on. Each Enter writes the byte and goes to the next address; to continue somewhere else, click that cell. The browser keeps your program between visits, and SHARE gives a link to it, at the speed you chose.

### 7.1 Add two numbers

```
Address  Bytes        Source             Comment
-------  -----------  ----------------   -------------------------------
  0      0x20 0x10    LDA 0x10           AC ← MEM[0x10]
  2      0x30 0x11    ADD 0x11           AC ← AC + MEM[0x11]
  4      0x10 0x12    STA 0x12           MEM[0x12] ← AC
  6      0xF0         HLT
  ...
 0x10    0x07                            First operand  (7)
 0x11    0x05                            Second operand (5)
 0x12    0x00                            Result slot
```

After running, `MEM[0x12] = 0x0C` (= 12), `AC = 0x0C`, `PC = 7`, `N = 0`, `Z = 0`, `Halted = true`.

### 7.2 Loop: count down from 10 to 0

```
Address  Bytes        Source             Comment
-------  -----------  ----------------   -------------------------------
  0      0x20 0x10    LDA 0x10           AC ← counter
  2      0xA0 0x0A    JZ  0x0A           If zero, jump to HLT
  4      0x30 0x11    ADD 0x11           AC ← AC + (-1)
  6      0x10 0x10    STA 0x10           counter ← AC
  8      0x80 0x00    JMP 0x00           Loop
 10      0xF0         HLT
 0x10    0x0A                            counter = 10
 0x11    0xFF                            two's-complement −1
```

`ADD 0x11` with the constant `0xFF` acts as decrement — a Neander idiom worth teaching up front.

## 8. Debugger API

The same `Debugger` module powers all four simulators ([Debugger.fs](https://github.com/fdcastel/ArchSims/blob/master/fs/ArchSims.Core/Debugger.fs)). For Neander, the natural wiring is:

```fsharp
CreateDebugger
    (fun () -> int cpu.Registers.ProgramCounter)
    (fun () -> Step cpu; cpu.Registers.Flags.Halted)
```

Exposed operations: `DebuggerStep`, `DebuggerRun maximumInstructions`, `DebuggerSetBreakpoint address`, `DebuggerClearBreakpoint address`, `DebuggerReset`. Stop reasons: `Halted`, `Breakpoint`, `RunningForever`, `None`.

A UI that wires to this gets step / run / breakpoints for free.

## 9. UI Design Suggestions

These ideas guided the web version. Each item ends with what the web version does.

1. **One-screen rule.** 256 bytes fit in a 16×16 hex grid. Render memory, registers, flags, and a small disassembly panel all on one screen; scrolling defeats the teaching purpose of Neander. *Web: yes. A phone shows the registers, and the memory or the DISASSEMBLY list.*
2. **Memory grid with three overlays.** Color the cell at `PC` (next-to-execute), the cell at `IR.OperandAddress` (about to be read/written), and any cell written last step. Keep the scheme consistent across the whole simulator family. *Web: the legend above the grid names the colors: PC, IR (the instruction that just ran), READ and WRITE (the cell that it read or wrote), BP (breakpoint) and DATA.*
3. **Register tiles.** Two tiles: `AC` and `PC`. Show each simultaneously in hex, decimal, and binary. The machine is small enough that showing all three bases costs nothing and helps with flag intuition (why does `ADD` flip `N` here?). *Web: yes.*
4. **Flag lamps.** Exactly three: `N`, `Z`, `Halted`. Render as LEDs. At reset `Z` is on — make sure this is reflected. *Web: yes. A ring marks a lamp that the last instruction changed.*
5. **IR decomposition widget.** Show the IR opcode byte as two hex nibbles with the high nibble labeled "instruction" (decodes to the mnemonic) and the low nibble "unused". This is a direct visual lead-in to Ramses, where the low nibble gains meaning. *Web: yes, bit by bit.*
6. **Disassembly strip.** Walk memory from address 0, decode 1- or 2-byte instructions inline, and render as an address/bytes/mnemonic list. Mark the instruction that will be fetched next. Since there is only one addressing mode, the disassembly is trivial — `LDA 123` with no decoration needed. *Web: yes, with the operand in decimal. The disassembler is `neanderDisassembleInstruction` in [neander.ts](https://github.com/fdcastel/ArchSims/blob/master/web/src/core/neander.ts); the F# core has none for Neander.*
7. **Data/code ambiguity.** Neander has no way to tell code from data. A useful UI affordance: let the user mark byte ranges as "data (hex)" or "code" and render them differently in the memory grid. The CPU does not care — this is purely a teaching aid. *Web: choose DATA under the memory grid and click a byte. Shift+click marks all bytes up to there.*
8. **"What if I changed this?" mode.** Because the machine is so small, clicking any memory cell to edit its byte and then stepping is a powerful exploration. The core exposes `cpu.Memory.Data` directly — a UI can mutate it freely between steps. *Web: choose VALUE under the memory grid, click a cell and type.*
9. **Missing features are the lesson.** Consider tooltips on the gaps in the opcode table ("0x70 is used by Ahmes for SUB"). A UI that motivates the next simulator is a teaching tool; a UI that pretends the family doesn't exist is just a visualizer. *Web: a hint under the flags says it.*
10. **Step-through animation.** Fetch is easy to split visually: (a) PC points to opcode, (b) opcode moves into IR, (c) PC advances, (d) operand byte moves into IR.OperandAddress, (e) PC advances again. Execute is one cycle: arrow from IR.OperandAddress to the memory cell, arrow back to AC (or the other way for STA). Slow-stepping this for beginners explains more than any text. *Web: no. STEP runs one whole instruction.*
11. **Breakpoints.** The `DebuggerSetBreakpoint` API takes an address; clicking an address in the memory grid to toggle a breakpoint is the cheapest, clearest binding. *Web: yes, and a click on a line of the DISASSEMBLY list does the same.*
12. **Memory files.** The original saves `0x03 'N' 'D' 'R'`, then each of the 256 bytes of memory followed by a zero. *Web: SAVE .MEM and LOAD .MEM in the SERVICE panel write and read these files.*

The web version also has STEP BACK, which undoes the last instructions (up to 10,000), and sample programs in the SERVICE panel.
