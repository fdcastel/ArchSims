namespace Ufrgs.Inf.ArchSims.Assemblers.Tests.Cesar

open NUnit.Framework

open Ufrgs.Inf.ArchSims.Core.Memory
open Ufrgs.Inf.ArchSims.Core.Cesar
open Ufrgs.Inf.ArchSims.Assemblers.Cesar.CesarAssembler

open Ufrgs.Inf.ArchSims.Core.Tests.Cesar
open Ufrgs.Inf.ArchSims.Core.Tests.Utils

[<TestFixture>]
type CesarAssemblerTests() = 
    inherit CesarTests()

    [<Test>]
    member this.``CesarAssembler: AssembleInstruction works as expected``() =
        AssembleInstruction "NOP" |>== [byte Instruction.Nop]
        AssembleInstruction "HLT" |>== [byte Instruction.Hlt]

        AssembleInstruction "CCC" |>== [byte Instruction.Ccc]
        AssembleInstruction "CCC NZVC" |>== [byte Instruction.Ccc ||| byte Flag.Negative ||| byte Flag.Zero ||| byte Flag.Overflow ||| byte Flag.Carry]
        AssembleInstruction "SCC" |>== [byte Instruction.Scc]
        AssembleInstruction "SCC ZC" |>== [byte Instruction.Scc ||| byte Flag.Zero ||| byte Flag.Carry]

        AssembleInstruction "BR 0" |>== [byte Instruction.Br; 0uy]
        AssembleInstruction "BNE 10" |>== [byte Instruction.Bne; 10uy]
        AssembleInstruction "BNE -10" |>== [byte Instruction.Bne; 246uy]
        AssembleInstruction "BNE 246" |>== [byte Instruction.Bne; 246uy]

        AssembleInstruction "JMP (R7)+" |>== [byte Instruction.Jmp; byte Register.R7 ||| byte AddressMode.RegPostInc]
        AssembleInstruction "JMP ((R7)+)" |>== [byte Instruction.Jmp; byte Register.R7 ||| byte AddressMode.RegPostIncIndirect]

        AssembleInstruction "JMP #10" |>== [byte Instruction.Jmp; byte Register.R7 ||| byte AddressMode.RegPostInc; 0uy; 10uy] // Valid, but not useful
        AssembleInstruction "JMP 10" |>== [byte Instruction.Jmp; byte Register.R7 ||| byte AddressMode.RegPostIncIndirect; 0uy; 10uy]
        AssembleInstruction "JMP #-10" |>== [byte Instruction.Jmp; byte Register.R7 ||| byte AddressMode.RegPostInc; 255uy; 246uy] // Valid, but not useful
        AssembleInstruction "JMP -10" |>== [byte Instruction.Jmp; byte Register.R7 ||| byte AddressMode.RegPostIncIndirect; 255uy; 246uy]

        AssembleInstruction "SOB R1, 123" |>== [byte Instruction.Sob ||| byte Register.R1; 123uy]
        AssembleInstruction "SOB R2, -22" |>== [byte Instruction.Sob ||| byte Register.R2; 234uy]

        AssembleInstruction "JSR R2, (R7)+" |>== [byte Instruction.Jsr ||| byte Register.R2; byte Register.R7 ||| byte AddressMode.RegPostInc]
        AssembleInstruction "JSR R3, ((R7)+)" |>== [byte Instruction.Jsr ||| byte Register.R3; byte Register.R7 ||| byte AddressMode.RegPostIncIndirect]

        AssembleInstruction "RTS R4" |>== [byte Instruction.Rts ||| byte Register.R4]

        AssembleInstruction "NOT #15" |>== [byte Instruction.Not; byte Register.R7 ||| byte AddressMode.RegPostInc; 0uy; 15uy]
        AssembleInstruction "NOT 15"  |>== [byte Instruction.Not; byte Register.R7 ||| byte AddressMode.RegPostIncIndirect; 0uy; 15uy]

        AssembleInstruction "NOT R7" |>== [byte Instruction.Not; byte Register.R7 ||| byte AddressMode.Register]
        AssembleInstruction "NOT (R7)+" |>== [byte Instruction.Not; byte Register.R7 ||| byte AddressMode.RegPostInc]
        AssembleInstruction "NOT -(R7)" |>== [byte Instruction.Not; byte Register.R7 ||| byte AddressMode.RegPreDec]
        AssembleInstruction "NOT 2(R7)" |>== [byte Instruction.Not; byte Register.R7 ||| byte AddressMode.Indexed; 0uy; 2uy]
        AssembleInstruction "NOT (R7)" |>== [byte Instruction.Not; byte Register.R7 ||| byte AddressMode.RegisterIndirect]
        AssembleInstruction "NOT ((R7)+)" |>== [byte Instruction.Not; byte Register.R7 ||| byte AddressMode.RegPostIncIndirect]
        AssembleInstruction "NOT (-(R7))" |>== [byte Instruction.Not; byte Register.R7 ||| byte AddressMode.RegPreDecIndirect]
        AssembleInstruction "NOT (2(R7))" |>== [byte Instruction.Not; byte Register.R7 ||| byte AddressMode.IndexedIndirect; 0uy; 2uy]

        let e = EncodeInstructionTwoOperand Instruction.Mov AddressMode.RegPostInc Register.R7 AddressMode.Register Register.R1
        AssembleInstruction "MOV #10, R1" |>== [byte (e >>> 8); byte e; 0uy; 10uy]

        let f = EncodeInstructionTwoOperand Instruction.Mov AddressMode.RegPostIncIndirect Register.R7 AddressMode.Register Register.R2
        AssembleInstruction "MOV 1000, R2" |>== [byte (f >>> 8); byte f; 3uy; 232uy]

        let g = EncodeInstructionTwoOperand Instruction.Mov AddressMode.Register Register.R1 AddressMode.RegPostInc Register.R2
        AssembleInstruction "MOV R1, (R2)+" |>== [byte (g >>> 8); byte g]

        let h = EncodeInstructionTwoOperand Instruction.Mov AddressMode.RegisterIndirect Register.R1 AddressMode.RegPreDec Register.R2
        AssembleInstruction "MOV (R1), -(R2)" |>== [byte (h >>> 8); byte h]

        let i = EncodeInstructionTwoOperand Instruction.Mov AddressMode.Indexed Register.R1 AddressMode.RegPostIncIndirect Register.R2
        AssembleInstruction "MOV 10(R1), ((R2)+)" |>== [byte (i >>> 8); byte i; 0uy; 10uy]

        let j = EncodeInstructionTwoOperand Instruction.Mov AddressMode.IndexedIndirect Register.R1 AddressMode.IndexedIndirect Register.R2
        AssembleInstruction "MOV (10(R1)), (20(R2))" |>== [byte (j >>> 8); byte j; 0uy; 10uy; 0uy; 20uy]

        let k = EncodeInstructionTwoOperand Instruction.Mov AddressMode.RegPreDecIndirect Register.R1 AddressMode.IndexedIndirect Register.R2
        AssembleInstruction "MOV (-(R1)), (20(R2))" |>== [byte (k >>> 8); byte k; 0uy; 20uy]

        AssembleInstruction "MOV #32768, R1" |>== [147uy; 193uy; 128uy; 0uy]
        AssembleInstruction "MOV #-32768, R1" |>== [147uy; 193uy; 128uy; 0uy]
        AssembleInstruction "MOV #65535, R1" |>== [147uy; 193uy; 255uy; 255uy]
        AssembleInstruction "MOV #-1, R1" |>== [147uy; 193uy; 255uy; 255uy]

    [<Test>]
    member this.``CesarAssembler: AssembleProgram works as expected``() =
        let program = """
            MOV #10, R1
            MOV 1000, R2
            MOV :L1, R3
            MOV :L2, R4
            MOV :L2, R5
        :L1
            HLT              ; End of program
            NOP
            NOP
            BR :L1           ; Test branch/jump backwards
            SOB R1, :L1
            JMP :L1
            BR :L3           ; Test branch/jump forward
            SOB R3, :L1
            JMP :L3
            NOP
            NOP
        :L3
            JMP :L2
        @1000
            0                ; R2 value
            123
        :L2
            1234             ; R4,R5 value
        """

        let expectedProgram = [|147uy;193uy;0uy;10uy;          // MOV #10, R1
                                155uy;194uy;3uy;232uy;         // MOV 1000, R2
                                155uy;195uy;0uy;20uy;          // MOV :L1, R3     (:L1 = 20)
                                155uy;196uy;3uy;234uy;         // MOV :L2, R4     (:L2 = 1002)
                                155uy;197uy;3uy;234uy;         // MOV :L2, R5
                                240uy;                         // HLT
                                0uy;                           // NOP
                                0uy;                           // NOP
                                48uy;251uy;                    // BR :L1          (-5)
                                81uy;7uy;                      // SOB R1, :L1     (7)
                                64uy;47uy;0uy;20uy;            // JMP :L1
                                48uy;8uy;                      // BR :L3          (8)
                                83uy;15uy;                     // SOB R3, :L1     (15)
                                64uy;47uy;0uy;41uy;            // JMP :L3         (:L3 = 41)
                                0uy;                           // NOP
                                0uy;                           // NOP
                                64uy;47uy;3uy;234uy;|]         // JMP :L2

        let expectedData = [|0uy;123uy;4uy;210uy|]

        AssembleProgram base.Cpu program
        expectedProgram |> equalsArr (Array.sub base.Cpu.Memory.Data 0 45)
        expectedData |> equalsArr (Array.sub base.Cpu.Memory.Data 1000 4)

        Step base.Cpu
        Step base.Cpu
        Step base.Cpu
        Step base.Cpu
        Step base.Cpu
        Step base.Cpu
        this.AssertCesarState [R1 10us; R2 123us; R3 61440us; R4 1234us; R5 1234us; ProgramCounter 21us; FlagsHalted true]

    [<Test>]
    member this.``CesarAssembler: #:Label is the address of the label as a number``() =
        let assembled source =
            let cpu = CreateCpu()
            AssembleProgram cpu source
            cpu.Memory.Data
        let labels = "MOV #:List, R1\n:L1\nMOV (R1)+, R0\nCMP R1, #:L1\nHLT\n@1000\n:List\n1234"
        let numbers = "MOV #1000, R1\nMOV (R1)+, R0\nCMP R1, #4\nHLT\n@1000\n1234"
        assembled numbers |> equalsArr (assembled labels)

        AssembleProgram this.Cpu labels
        Step this.Cpu
        Step this.Cpu
        this.AssertCesarState [R0 1234us; R1 1002us; ProgramCounter 6us]
        Assert.That(System.Action(fun () -> AssembleProgram this.Cpu "NOP\nMOV #:L1, R1"),
            Throws.TypeOf<System.Exception>()
                .With.Message.EqualTo("Line 2: undefined label: L1"))

    [<Test>]
    member this.``CesarAssembler: AssembleProgram fails with undeclared label``() =
        let test() = 
            AssembleProgram this.Cpu "JMP :L1"
        Assert.That(System.Action test, 
            Throws.TypeOf<System.Exception>()
                .With.Message.EqualTo("Line 1: undefined label: L1"));

    [<Test>]
    member this.``CesarAssembler: errors tell the line``() =
        let errors = [
            "NOP\n:L1\nNOP\n:L1",                             "Line 4: duplicate label: L1"
            "NOP\nMOV R1, :L1\nBR :L1",                        "Line 2: undefined label: L1"
            "@65535 1\n2",                                     "Line 2: the program does not fit in memory"
            "@65535\n256",                                     "Line 2: the program does not fit in memory"
            "@65535\nBR 1",                                    "Line 2: the program does not fit in memory"
            "BR :L1\nBR :L2\n:L1\nBR :L3\nBR :L2",             "Line 2: undefined label: L2" // The first one.
            "NOP\nBR :L1\n@1000\n:L1",                        "Line 2: label out of reach of the branch: L1" // The branch, not the label.
            ":L1\n@1000\nBR :L1",                             "Line 3: label out of reach of the branch: L1"
            "NOP\nSOB R1, 128",                               "Line 2: SOB offset out of range -128..127: 128"
            "NOP\nJMP R1",                                    "Line 2: JMP and JSR cannot take a register as the target"
        ]
        for source, message in errors do
            Assert.That(System.Action(fun () -> AssembleProgram this.Cpu source),
                Throws.TypeOf<System.Exception>().With.Message.EqualTo(message), source)

    [<Test>]
    member this.``CesarAssembler: AssembleProgram fails with far branches``() =
        let test() = 
            AssembleProgram this.Cpu """
                BR :L1
            @1000
            :L1
                HLT
            """
        Assert.That(System.Action test, 
            Throws.TypeOf<System.Exception>()
                .With.Message.EqualTo("Line 2: label out of reach of the branch: L1"));

    [<Test>]
    member this.``CesarAssembler: a jump to a register is an error``() =
        for source in ["JMP R1"; "JSR R1, R2"] do
            Assert.That(System.Action(fun () -> AssembleInstruction source |> ignore),
                Throws.TypeOf<System.Exception>()
                    .With.Message.EqualTo("JMP and JSR cannot take a register as the target"), source)

    [<Test>]
    member this.``CesarAssembler: SOB reaches a label from 127 bytes back to 128 ahead``() =
        let run source address =
            AssembleProgram this.Cpu source
            this.Cpu.Registers.R.[1] <- 2us
            this.Cpu.Registers.R.[7] <- address
            Step this.Cpu

        run ":L1 @125 SOB R1, :L1" 125us
        this.Cpu.Memory.Data.[126] |>== 127uy
        this.AssertCesarState [R1 1us; ProgramCounter 0us]
        run "@200 SOB R1, :L2 @330 :L2" 200us
        this.Cpu.Memory.Data.[201] |>== 0x80uy
        this.AssertCesarState [R1 1us; ProgramCounter 330us]

        for source in [":L1 @126 SOB R1, :L1"; "SOB R1, :L1 @131 :L1"] do
            Assert.That(System.Action(fun () -> AssembleProgram this.Cpu source),
                Throws.TypeOf<System.Exception>()
                    .With.Message.EqualTo("Line 1: label out of reach of the branch: L1"), source)

    [<Test>]
    member this.``CesarAssembler: SOB with a number outside -128..127 is an error``() =
        AssembleInstruction "SOB R1, 127" |>== [byte Instruction.Sob ||| byte Register.R1; 127uy]
        AssembleInstruction "SOB R1, -128" |>== [byte Instruction.Sob ||| byte Register.R1; 128uy]
        for source in ["SOB R1, 128"; "SOB R1, -129"] do
            Assert.That(System.Action(fun () -> AssembleInstruction source |> ignore), Throws.TypeOf<System.Exception>(), source)

    [<Test>]
    member this.``CesarAssembler: a number that does not fit is an error``() =
        let errors = [
            "MOV #65536, R1",    "value out of range -32768..65535: 65536"
            "MOV #-32769, R1",   "value out of range -32768..65535: -32769"
            "MOV R1, 65536",     "value out of range -32768..65535: 65536"
            "CLR 0x10000(R1)",   "value out of range -32768..65535: 65536"
            "CLR (65536(R1))",   "value out of range -32768..65535: 65536"
            "JMP 65536",         "value out of range -32768..65535: 65536"
            "65536",             "value out of range -32768..65535: 65536"
            "-32769",            "value out of range -32768..65535: -32769"
            "3000000000",        "value out of range -32768..65535: 3000000000"
            "@65536",            "address out of range 0..65535: 65536"
            "@-1",               "address out of range 0..65535: -1"
            "BR 256",            "branch offset out of range -128..255: 256"
            "BNE -129",          "branch offset out of range -128..255: -129"
            "SOB R1, 40000",     "SOB offset out of range -128..127: 40000"
        ]
        for source, message in errors do
            Assert.That(System.Action(fun () -> AssembleProgram this.Cpu ("NOP\n" + source)),
                Throws.TypeOf<System.Exception>().With.Message.EqualTo("Line 2: " + message), source)

    [<Test>]
    member this.``CesarAssembler: the largest and the smallest numbers fit``() =
        let programs = [
            "65535 -32768",      [0xFFuy; 0xFFuy; 0x80uy; 0x00uy]
            "MOV #65535, R1",    [0x93uy; 0xC1uy; 0xFFuy; 0xFFuy]
            "BR 255 BR -128",    [0x30uy; 0xFFuy; 0x30uy; 0x80uy]
        ]
        for source, bytes in programs do
            AssembleProgram this.Cpu source
            List.ofArray this.Cpu.Memory.Data.[0 .. bytes.Length - 1] |>== bytes
        AssembleProgram this.Cpu "@65535 7"
        this.Cpu.Memory.Data.[65535] |>== 7uy
