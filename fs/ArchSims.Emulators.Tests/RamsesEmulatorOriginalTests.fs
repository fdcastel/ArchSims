namespace Ufrgs.Inf.ArchSims.Emulators.Tests

open NUnit.Framework

open Ufrgs.Inf.ArchSims.Core.Tests.Original
open Ufrgs.Inf.ArchSims.Emulators

[<TestFixture>]
type RamsesEmulatorOriginalTests() =
    let ramses() =
        let cpu = RamsesEmulator.CreateCpu()
        RamsesEmulator.Reset cpu
        let r, f = cpu.Registers, cpu.Registers.Flags
        {
            Memory = cpu.Memory.Data
            MemorySize = 256
            GetRegisters = fun () -> [int r.Ra; int r.Rb; int r.Rx; int r.Hidden; int r.ProgramCounter]
            SetRegisters = fun values ->
                r.Ra <- byte values.[0]
                r.Rb <- byte values.[1]
                r.Rx <- byte values.[2]
                r.Hidden <- byte values.[3]
                r.ProgramCounter <- byte values.[4]
            Flags = [
                'N', (fun () -> f.Negative), (fun v -> f.Negative <- v)
                'Z', (fun () -> f.Zero), (fun v -> f.Zero <- v)
                'C', (fun () -> f.Carry), (fun v -> f.Carry <- v)]
            Halted = fun () -> f.Halted
            Step = fun () -> RamsesEmulator.Step cpu
            Accesses = None
            Disassemble = None
        }

    static member Sections = sections "ramses.txt"

    [<TestCaseSource("Sections")>]
    member this.``RamsesEmulator, as the original``(title: string) = checkSection "ramses.txt" ramses title
