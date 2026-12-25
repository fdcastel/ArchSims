namespace Ufrgs.Inf.ArchSims.Assemblers.Tests

open System.Text.RegularExpressions

open NUnit.Framework

open Ufrgs.Inf.ArchSims.Assemblers.Cesar
open Ufrgs.Inf.ArchSims.Assemblers.Ramses
open Ufrgs.Inf.ArchSims.Core
open Ufrgs.Inf.ArchSims.Core.Tests.Original

[<TestFixture>]
type OriginalAssemblerTests() =

    [<Test>]
    member this.``Ramses assembler, as the original``() =
        checkAssembler "ramses-assembler.txt" (RamsesAssembler.AssembleInstruction >> Seq.ofList)

    [<Test>]
    member this.``Cesar assembler, as the original``() =
        checkAssembler "cesar-assembler.txt" (fun line ->
            let address = System.Convert.ToInt32(line.Substring(0, 4), 16)
            let target = Regex.Match(line, @" A(\d+)$")
            let source = Regex.Replace(line.Substring 5, @" A\d+$", " :Target")
            let label = if target.Success then sprintf "@%s :Target" target.Groups.[1].Value else ""
            let cpu = Cesar.CreateCpu()
            CesarAssembler.AssembleProgram cpu (sprintf "%s @%i %s" label address source)
            let size = List.length (CesarAssembler.AssembleInstruction source)
            Seq.ofArray cpu.Memory.Data.[address .. address + size - 1])
