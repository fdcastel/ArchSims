namespace Ufrgs.Inf.ArchSims.Core

module Memory =

    type Memory = {
        Data: byte array
        mutable ReadCount: int
        mutable WriteCount: int
    }

    let CreateMemory length = {
        Data = Array.zeroCreate length
        ReadCount = 0
        WriteCount = 0
    }
        
    let MemoryReset memory =
        Array.fill memory.Data 0 memory.Data.Length 0uy
        memory.ReadCount <- 0
        memory.WriteCount <- 0
        
    let MemoryReadByte memory address =
        memory.ReadCount <- memory.ReadCount + 1
        memory.Data.[address]

    let MemoryWriteByte memory address value =
        memory.WriteCount <- memory.WriteCount + 1
        memory.Data.[int address] <- value

    let private nextAddress memory address =
        (address + 1) % memory.Data.Length // A word at the last address continues at address 0.

    let MemoryReadWordBigEndian memory address =
        let hi = uint16 (MemoryReadByte memory address) <<< 8
        let lo = uint16 (MemoryReadByte memory (nextAddress memory address))
        hi ||| lo

    let MemoryWriteWordBigEndian memory address (value: uint16) =
        MemoryWriteByte memory address (byte (value >>> 8))
        MemoryWriteByte memory (nextAddress memory address) (byte value)

    /// A .mem file of the original simulators: 0x03, a signature of three letters, and the
    /// memory. On the 8-bit machines, a zero follows each byte.
    let MemoryFile memory (signature: string) =
        let cell = if memory.Data.Length = 256 then (fun b -> [|b; 0uy|]) else Array.singleton
        Array.concat [
            [|0x03uy|]
            System.Text.Encoding.ASCII.GetBytes signature
            Array.collect cell memory.Data]

    let MemoryLoad memory address (value: byte list) =
        let source = List.toArray value
        Array.blit source 0 memory.Data address source.Length
