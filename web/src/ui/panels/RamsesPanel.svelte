<script lang="ts">
  import { assembleProgram } from '../../assemblers/ramses';
  import {
    createRamsesCpu,
    ramsesDisassembleInstruction,
    RamsesAddressMode,
    RamsesAddressModeMask,
    RamsesInstruction,
    RamsesInstructionMask,
    RamsesRegister,
    RamsesRegisterMask,
    ramsesRegistersReset,
    ramsesStep,
  } from '../../core/ramses';
  import MachinePanel from './MachinePanel.svelte';
  import RegisterTile from './RegisterTile.svelte';
  import SourceView from './SourceView.svelte';
  import { fmtBin8, fmtHex2 } from './format';
  import { createMachine } from './machine.svelte';
  import type { BitGroup, FlagSpec, MemoryArrow, OperandRow } from './types';

  const machine = createMachine({
    name: 'ramses',
    cpu: createRamsesCpu(),
    step: ramsesStep,
    resetRegisters: ramsesRegistersReset,
    programCounter: (r) => r.programCounter,
    disassemble: ramsesDisassembleInstruction,
    assemble: assembleProgram,
  });

  const REGISTER_NAMES: Record<number, string> = {
    [RamsesRegister.Ra]: 'RA',
    [RamsesRegister.Rb]: 'RB',
    [RamsesRegister.Rx]: 'RX',
    [RamsesRegister.Hidden]: '?',
  };
  const MODE_NAMES: Record<number, string> = {
    [RamsesAddressMode.Direct]: 'DIRECT',
    [RamsesAddressMode.Indirect]: 'INDIRECT',
    [RamsesAddressMode.Immediate]: 'IMMED.',
    [RamsesAddressMode.Indexed]: 'INDEXED',
  };
  const WITHOUT_REGISTER: readonly number[] = [
    RamsesInstruction.Nop,
    RamsesInstruction.Jmp,
    RamsesInstruction.Jn,
    RamsesInstruction.Jz,
    RamsesInstruction.Jc,
    RamsesInstruction.Jsr,
    RamsesInstruction.Hlt,
  ];

  const view = $derived(machine.view);
  const regs = $derived(view.registers);
  const instruction = $derived(view.instruction);
  const opCode = $derived(regs.instructionRegister.opCode);
  const operation = $derived(opCode & RamsesInstructionMask);
  const register = $derived(
    WITHOUT_REGISTER.includes(operation) ? null : opCode & RamsesRegisterMask,
  );
  const effectiveAddress = $derived(
    instruction?.size === 2 ? regs.instructionRegister.operandAddress : null,
  );
  const mode = $derived(effectiveAddress === null ? null : opCode & RamsesAddressModeMask);
  const modeName = $derived(mode === null ? '' : (MODE_NAMES[mode] ?? ''));

  const groups = $derived<BitGroup[]>([
    {
      label: 'I I I I',
      bits: opCode >>> 4,
      width: 4,
      subLabel: instruction?.text.split(' ')[0] ?? '—',
      color: 'I',
    },
    {
      label: 'R R',
      bits: (opCode & RamsesRegisterMask) >>> 2,
      width: 2,
      subLabel: register === null ? '—' : (REGISTER_NAMES[register] ?? '—'),
      color: 'R',
    },
    {
      label: 'M M',
      bits: opCode & RamsesAddressModeMask,
      width: 2,
      subLabel: modeName || '—',
      color: 'M',
    },
  ]);

  const arrows = $derived.by<MemoryArrow[]>(() => {
    if (!instruction || effectiveAddress === null) return [];
    const { address } = instruction;
    const result = [{ from: (address + 1) & 0xff, to: effectiveAddress, label: modeName }];
    if (operation !== RamsesInstruction.Jsr) return result;
    // There is no stack: the address of the next instruction goes into the routine.
    const label = `RETURN ${fmtHex2(address + 2)}`;
    const from = (address + 2) & 0xff;
    return [...result, { from, to: effectiveAddress, label, color: '#ef4444', otherSide: true }];
  });

  const operands = $derived.by<OperandRow[]>(() => {
    const rows = [{ key: 'OPCODE', value: fmtHex2(opCode), hint: fmtBin8(opCode) }];
    if (instruction && effectiveAddress !== null) {
      const operand = view.bytes[(instruction.address + 1) & 0xff] ?? 0;
      const text = fmtHex2(effectiveAddress);
      rows.push({ key: 'OPERAND', value: fmtHex2(operand), hint: fmtBin8(operand) });
      rows.push({ key: 'EFF. ADDR', value: text, hint: `→ MEM[${text}]` });
    }
    return rows;
  });

  const { flag } = machine;
  const flags = $derived<FlagSpec[]>([
    { label: 'N', sub: 'neg', ...flag('negative') },
    { label: 'Z', sub: 'zero', ...flag('zero') },
    { label: 'C', sub: 'carry', ...flag('carry') },
    { label: 'HLT', sub: 'halt', ...flag('halted'), red: true },
  ]);
</script>

<MachinePanel
  {machine}
  title="RAMSES"
  sub="8-BIT · THREE REGS · 4 ADDRESSING MODES"
  serial="SN-0117 / AP-1985"
  rightColumn="20rem"
  listHeight="270px"
  {flags}
  {groups}
  {operands}
  operandRows={3}
  {effectiveAddress}
  {arrows}
  disassembly={machine.disassembly(0, 256)}
>
  {#snippet registers()}
    <div class="tiles">
      <RegisterTile name="RA" value={regs.ra} active={register === RamsesRegister.Ra} />
      <RegisterTile name="RB" value={regs.rb} active={register === RamsesRegister.Rb} />
      <RegisterTile
        name="RX"
        value={regs.rx}
        active={register === RamsesRegister.Rx || mode === RamsesAddressMode.Indexed}
        hint="index"
      />
      <RegisterTile name="PC" value={regs.programCounter} hint="program counter" />
    </div>
  {/snippet}
  {#snippet belowMemory()}
    {#if operation === RamsesInstruction.Jsr}
      <div class="note">
        <span class="note-key">JSR</span> There is no stack: the return address goes <b>into</b> the called
        routine (red arrow).
      </div>
    {/if}
  {/snippet}
  {#snippet belowDisassembly()}
    <SourceView {machine} />
  {/snippet}
</MachinePanel>
