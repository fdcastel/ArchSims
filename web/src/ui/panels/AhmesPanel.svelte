<script lang="ts">
  import {
    ahmesDecodeInstruction,
    ahmesDisassembleInstruction,
    AhmesInstruction,
    ahmesRegistersReset,
    ahmesStep,
    createAhmesCpu,
    type AhmesCategory,
  } from '../../core/ahmes';
  import MachinePanel from './MachinePanel.svelte';
  import RegisterTile from './RegisterTile.svelte';
  import ShiftRotateAnimation, { type ShiftOp } from './ShiftRotateAnimation.svelte';
  import { fmtBin8, fmtHex2 } from './format';
  import { createMachine } from './machine.svelte';
  import type { BitGroup, FlagSpec, OperandRow } from './types';

  const machine = createMachine({
    name: 'ahmes',
    cpu: createAhmesCpu(),
    step: ahmesStep,
    resetRegisters: ahmesRegistersReset,
    programCounter: (r) => r.programCounter,
    disassemble: ahmesDisassembleInstruction,
  });
  const { tweaks } = machine;

  const view = $derived(machine.view);
  const regs = $derived(view.registers);
  const opCode = $derived(regs.instructionRegister.opCode);
  const operandAddress = $derived(
    view.instruction?.size === 2 ? regs.instructionRegister.operandAddress : null,
  );

  const SHIFT_OPS: Record<number, ShiftOp> = {
    [AhmesInstruction.Shr]: 'shr',
    [AhmesInstruction.Shl]: 'shl',
    [AhmesInstruction.Ror]: 'ror',
    [AhmesInstruction.Rol]: 'rol',
  };

  const shiftOp = $derived(SHIFT_OPS[ahmesDecodeInstruction(opCode)] ?? null);

  // The low nibble tells the conditional jumps and the shifts apart.
  const lowNibbleUse = $derived(
    opCode >= 0x90 && opCode <= 0xbf ? 'sub-op' : shiftOp ? 'shift/rot' : '—',
  );

  const groups = $derived<BitGroup[]>([
    {
      label: 'I I I I',
      bits: opCode >>> 4,
      width: 4,
      subLabel: view.instruction?.text.split(' ')[0] ?? '—',
      color: 'I',
    },
    { label: '- - - -', bits: opCode & 0x0f, width: 4, subLabel: lowNibbleUse, color: 'M' },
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
    { label: 'V', sub: 'ovfl', ...flag('overflow') },
    { label: 'C', sub: 'carry', ...flag('carry') },
    { label: 'B', sub: 'borrow', ...flag('borrow') },
    { label: 'HLT', sub: 'halt', ...flag('halted'), red: true },
  ]);

  // Tag each instruction with its group from the Ahmes manual §7.2.
  const CATEGORY_TAGS: Record<AhmesCategory, string> = {
    neander: 'N',
    arith: 'A',
    shift: 'S',
    'jump-ext': 'J',
    other: '—',
  };
  const disassembly = $derived(
    machine.disassembly(0, 256).map((item) => ({
      ...item,
      label:
        $tweaks.showAnnotations && !item.data
          ? CATEGORY_TAGS[ahmesDisassembleInstruction(item.bytes).category]
          : undefined,
    })),
  );
</script>

<MachinePanel
  {machine}
  title="AHMES"
  sub="8-BIT · AHMES EXTENSIONS · 24 OPCODES"
  serial="SN-0042 / AP-1973"
  rightColumn="18rem"
  {flags}
  flagsTitle="FLAGS · N Z V C B"
  {groups}
  {operands}
  operandRows={2}
  effectiveAddress={operandAddress}
  {disassembly}
  disassemblyTitle="DISASSEMBLY · N=classic A=arith S=shift J=jump-ext"
>
  {#snippet registers()}
    <div class="tiles">
      <RegisterTile name="AC" value={regs.accumulator} active hint="accumulator" />
      <RegisterTile name="PC" value={regs.programCounter} hint="program counter" />
    </div>
  {/snippet}
  {#snippet belowFlags()}
    <ShiftRotateAnimation ac={regs.accumulator} carry={regs.flags.carry} op={shiftOp} />
  {/snippet}
</MachinePanel>
