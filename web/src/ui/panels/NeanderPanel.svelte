<script lang="ts">
  import {
    createNeanderCpu,
    neanderDisassembleInstruction,
    neanderRegistersReset,
    neanderStep,
  } from '../../core/neander';
  import MachinePanel from './MachinePanel.svelte';
  import RegisterTile from './RegisterTile.svelte';
  import { fmtBin8, fmtHex2 } from './format';
  import { createMachine } from './machine.svelte';
  import type { BitGroup, FlagSpec, OperandRow } from './types';

  const machine = createMachine({
    name: 'neander',
    cpu: createNeanderCpu(),
    step: neanderStep,
    resetRegisters: neanderRegistersReset,
    programCounter: (r) => r.programCounter,
    disassemble: neanderDisassembleInstruction,
  });

  const view = $derived(machine.view);
  const regs = $derived(view.registers);
  const opCode = $derived(regs.instructionRegister.opCode);
  const operandAddress = $derived(
    view.instruction?.size === 2 ? regs.instructionRegister.operandAddress : null,
  );

  const groups = $derived<BitGroup[]>([
    {
      label: 'I I I I',
      bits: opCode >>> 4,
      width: 4,
      subLabel: view.instruction?.text.split(' ')[0] ?? '—',
      color: 'I',
    },
    { label: '- - - -', bits: opCode & 0x0f, width: 4, subLabel: 'unused', color: 'M' },
  ]);

  const operands = $derived.by<OperandRow[]>(() => {
    const rows = [{ key: 'OPCODE', value: fmtHex2(opCode), hint: fmtBin8(opCode) }];
    if (operandAddress !== null) {
      const text = fmtHex2(operandAddress);
      rows.push({ key: 'OPERAND', value: text, hint: `→ MEM[${text}]` });
    }
    return rows;
  });

  const { flag } = machine;
  const flags = $derived<FlagSpec[]>([
    { label: 'N', sub: 'neg', ...flag('negative') },
    { label: 'Z', sub: 'zero', ...flag('zero') },
    { label: 'HLT', sub: 'halt', ...flag('halted'), red: true },
  ]);
</script>

<MachinePanel
  {machine}
  title="NEANDER"
  sub="8-BIT · ACCUMULATOR · 256 BYTES"
  serial="SN-0001 / AP-1971"
  rightColumn="18rem"
  {flags}
  {groups}
  {operands}
  operandRows={2}
  effectiveAddress={operandAddress}
  disassembly={machine.disassembly(0, 256)}
>
  {#snippet registers()}
    <div class="tiles">
      <RegisterTile name="AC" value={regs.accumulator} active hint="accumulator" />
      <RegisterTile name="PC" value={regs.programCounter} hint="program counter" />
    </div>
  {/snippet}
  {#snippet belowFlags()}
    <div class="note">
      <span class="note-key">HINT</span>
      Neander ignores the low nibble. <b>0x70</b> is used by <a href="/ahmes">Ahmes</a> for SUB.
    </div>
  {/snippet}
</MachinePanel>
