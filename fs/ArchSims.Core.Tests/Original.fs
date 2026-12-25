namespace Ufrgs.Inf.ArchSims.Core.Tests

open System
open System.IO
open System.Text.RegularExpressions

open NUnit.Framework

/// Replays what the original simulators did, as recorded in oracle/vectors.
/// oracle/README.md describes the records, and where ArchSims differs on purpose.
module Original =

    let vectorsPath file =
        Path.Combine(__SOURCE_DIRECTORY__, "..", "..", "oracle", "vectors", file)

    let readLines file =
        File.ReadAllLines(vectorsPath file) |> Array.skip 1 |> Array.filter (fun line -> line <> "")

    let private parseHex (text: string) = Convert.ToInt32(text, 16)

    /// A machine that is ready to run one case.
    type Machine = {
        Memory: byte array                               // At least the machine's own memory
        MemorySize: int
        GetRegisters: unit -> int list                   // The Program Counter is the last one
        SetRegisters: int list -> unit
        Flags: (char * (unit -> bool) * (bool -> unit)) list
        Halted: unit -> bool
        Step: unit -> unit
        Accesses: (unit -> int) option                   // None: nothing to compare
        Disassemble: (byte list -> string * int) option  // None: nothing to compare
    }

    /// On Cesar, the original computes V from an inverted sign in ASR and ASL.
    let private correctOverflow (flags: string) =
        let overflow = flags.Contains "N" <> flags.Contains "C"
        match String.filter (fun f -> if f = 'V' then overflow else flags.IndexOf f >= 0) "NZVC" with
        | "" -> "-"
        | corrected -> corrected

    /// The text ArchSims shows on purpose where the original shows less, or something else.
    let private expectedText (theirs: string) (ours: string) =
        if not (Regex.IsMatch(theirs, "^[A-Z]{2}")) then                   // Undefined opcode
            if Regex.IsMatch(ours, @"^(NOP$|\?)") then ours else "NOP or ?"
        else
            let text = Regex.Replace(theirs, @"^(J\w+) (\d+) ?#(\d*)$", "$1 #$2$3") // Ramses "JMP 12#2"
            Regex.Replace(text, @"^(JMP|JSR R\d,) R\d$", "$1 ?")           // Illegal jump on Cesar

    /// Runs one recorded case. Returns our outcome and the original's, in the recorded form.
    let private replay (create: unit -> Machine) (line: string) =
        let input, output =
            match line.Split([|" > "|], StringSplitOptions.None) with
            | [|input; output|] -> input.Split ' ', output.Split ' '
            | _ -> failwithf "Invalid record: %s" line

        let machine = create()
        let size = machine.MemorySize
        let cesar = size > 256
        let toHex value = if cesar then sprintf "%04X" value else sprintf "%02X" value

        for block in input.[3].Split([|';'|], StringSplitOptions.RemoveEmptyEntries) do
            let address = parseHex (block.Substring(0, block.IndexOf '='))
            let bytes = block.Substring(block.IndexOf '=' + 1)
            for i = 0 to bytes.Length / 2 - 1 do
                machine.Memory.[(address + i) % size] <- byte (parseHex (bytes.Substring(i * 2, 2)))
        let registers = input.[1].Split ',' |> Array.map parseHex |> List.ofArray
        machine.SetRegisters registers
        for (letter, _, set) in machine.Flags do
            set (input.[2].IndexOf(letter: char) >= 0)

        let before = Array.sub machine.Memory 0 size
        let code = [for i in 0..5 -> before.[(List.last registers + i) % size]]
        for _ in 1 .. int output.[4] do
            machine.Step()

        let orDash text = if text = "" then "-" else text
        let flags = machine.Flags |> List.map (fun (letter, get, _) -> if get() then string letter else "")
        let changes =
            [for i in 0 .. size - 1 do
                if machine.Memory.[i] <> before.[i] then
                    yield sprintf "%s=%02X;" (toHex i) machine.Memory.[i]]
        let ours = [
            yield machine.GetRegisters() |> List.map toHex |> String.concat ","
            yield String.concat "" flags + (if machine.Halted() then "H" else "") |> orDash
            yield String.concat "" changes |> orDash
        ]
        let shift = cesar && (code.Head = 0x88uy || code.Head = 0x89uy)
        let theirs = [output.[0]; (if shift then correctOverflow output.[1] else output.[1]); output.[2]]

        let ourAccesses, theirAccesses =
            match machine.Accesses with
            | Some accesses -> [string (accesses())], [output.[3]]
            | None -> [], []
        let ourText, theirText =
            match machine.Disassemble with
            | Some disassemble when output.[5] <> "0" ->
                let text, textSize = disassemble code
                let text = Regex.Replace(text, " +", " ")
                let recorded = output.[6..] |> Array.filter (fun word -> word <> "") |> String.concat " "
                [string textSize; text], [output.[5]; expectedText recorded text]
            | _ -> [], []

        ours @ ourAccesses @ ourText |> String.concat " ", theirs @ theirAccesses @ theirText |> String.concat " "

    let private titles file =
        readLines file |> Array.filter (fun line -> line.StartsWith "# ") |> Array.map (fun line -> line.Substring 2)

    /// One test case for each title in the file.
    let sections file =
        titles file |> Array.map (fun title -> TestCaseData(title))

    let private failWith (wrong: string array) =
        if wrong.Length > 0 then
            Assert.Fail(sprintf "%i wrong:\n%s" wrong.Length (wrong |> Array.truncate 3 |> String.concat "\n"))

    let checkSection file create title =
        let lines = readLines file
        let start = 1 + Array.findIndex (fun line -> line = "# " + title) lines
        let cases = lines.[start..] |> Array.takeWhile (fun line -> not (line.StartsWith "# "))
        Assert.That(cases, Is.Not.Empty)
        cases
        |> Array.choose (fun line ->
            let ours, theirs = replay create line
            if ours = theirs then None else Some (sprintf "%s\n  ours:   %s\n  theirs: %s" line ours theirs))
        |> failWith

    /// Each line is "source > bytes", or "source > ERROR".
    let checkAssembler file (assemble: string -> byte seq) =
        readLines file
        |> Array.choose (fun line ->
            let separator = line.IndexOf " > "
            let source, theirs = line.Substring(0, separator), line.Substring(separator + 3)
            let ours =
                try assemble source |> Seq.map (sprintf "%02X") |> String.concat ""
                with _ -> "ERROR" // Our messages are different: only the refusal is compared.
            if ours = theirs then None else Some (sprintf "%s: ours %s, theirs %s" source ours theirs))
        |> failWith
