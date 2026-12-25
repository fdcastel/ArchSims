namespace Ufrgs.Inf.ArchSims.Core.Tests

open System.IO

open NUnit.Framework

open Ufrgs.Inf.ArchSims.Core
open Ufrgs.Inf.ArchSims.Core.Memory
open Ufrgs.Inf.ArchSims.Core.Tests.Original
open Ufrgs.Inf.ArchSims.Core.Tests.Utils

[<TestFixture>]
type OriginalTests() =
    let accesses memory = Some (fun () -> memory.ReadCount + memory.WriteCount)

    let neander() =
        let cpu = Neander.CreateCpu()
        let r, f = cpu.Registers, cpu.Registers.Flags
        {
            Memory = cpu.Memory.Data
            MemorySize = 256
            GetRegisters = fun () -> [int r.Accumulator; int r.ProgramCounter]
            SetRegisters = fun values ->
                r.Accumulator <- byte values.[0]
                r.ProgramCounter <- byte values.[1]
            Flags = [
                'N', (fun () -> f.Negative), (fun v -> f.Negative <- v)
                'Z', (fun () -> f.Zero), (fun v -> f.Zero <- v)]
            Halted = fun () -> f.Halted
            Step = fun () -> Neander.Step cpu
            Accesses = accesses cpu.Memory
            Disassemble = Option.None
        }

    let ahmes() =
        let cpu = Ahmes.CreateCpu()
        let r, f = cpu.Registers, cpu.Registers.Flags
        {
            Memory = cpu.Memory.Data
            MemorySize = 256
            GetRegisters = fun () -> [int r.Accumulator; int r.ProgramCounter]
            SetRegisters = fun values ->
                r.Accumulator <- byte values.[0]
                r.ProgramCounter <- byte values.[1]
            Flags = [
                'N', (fun () -> f.Negative), (fun v -> f.Negative <- v)
                'Z', (fun () -> f.Zero), (fun v -> f.Zero <- v)
                'V', (fun () -> f.Overflow), (fun v -> f.Overflow <- v)
                'C', (fun () -> f.Carry), (fun v -> f.Carry <- v)
                'B', (fun () -> f.Borrow), (fun v -> f.Borrow <- v)]
            Halted = fun () -> f.Halted
            Step = fun () -> Ahmes.Step cpu
            Accesses = accesses cpu.Memory
            Disassemble = Option.None
        }

    let ramses() =
        let cpu = Ramses.CreateCpu()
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
            Step = fun () -> Ramses.Step cpu
            Accesses = accesses cpu.Memory
            Disassemble = Some Ramses.DisassembleInstruction
        }

    let cesar() =
        let cpu = Cesar.CreateCpu()
        let r, f = cpu.Registers.R, cpu.Registers.Flags
        {
            Memory = cpu.Memory.Data
            MemorySize = 65536
            GetRegisters = fun () -> r |> Array.map int |> List.ofArray
            SetRegisters = List.iteri (fun i value -> r.[i] <- uint16 value)
            Flags = [
                'N', (fun () -> f.Negative), (fun v -> f.Negative <- v)
                'Z', (fun () -> f.Zero), (fun v -> f.Zero <- v)
                'V', (fun () -> f.Overflow), (fun v -> f.Overflow <- v)
                'C', (fun () -> f.Carry), (fun v -> f.Carry <- v)]
            Halted = fun () -> f.Halted
            Step = fun () -> Cesar.Step cpu
            Accesses = accesses cpu.Memory
            Disassemble = Some Cesar.DisassembleInstruction
        }

    static member NeanderSections = sections "neander.txt"
    static member AhmesSections = sections "ahmes.txt"
    static member RamsesSections = sections "ramses.txt"
    static member CesarSections = sections "cesar.txt"

    [<TestCaseSource("NeanderSections")>]
    member this.``Neander, as the original``(title: string) = checkSection "neander.txt" neander title

    [<TestCaseSource("AhmesSections")>]
    member this.``Ahmes, as the original``(title: string) = checkSection "ahmes.txt" ahmes title

    [<TestCaseSource("RamsesSections")>]
    member this.``Ramses, as the original``(title: string) = checkSection "ramses.txt" ramses title

    [<TestCaseSource("CesarSections")>]
    member this.``Cesar, as the original``(title: string) = checkSection "cesar.txt" cesar title

    [<TestCase("neander", "NDR")>]
    [<TestCase("ahmes", "AHM")>]
    [<TestCase("ramses", "RMS")>]
    member this.``Memory files, as the original``(name: string, signature: string) =
        let memory = CreateMemory 256
        memory.Data |> Array.iteri (fun i _ -> memory.Data.[i] <- byte (i * 7 + 3))
        MemoryFile memory signature |>== File.ReadAllBytes(vectorsPath (name + ".mem"))

    [<Test>]
    member this.``Memory file of Cesar, which the original saves without the last cell``() =
        let memory = CreateMemory 65536
        memory.Data |> Array.iteri (fun i _ -> memory.Data.[i] <- byte (i * 7 + (i >>> 8)))
        let theirs = File.ReadAllBytes(vectorsPath "cesar.mem")
        Array.truncate theirs.Length (MemoryFile memory "C16") |>== theirs
