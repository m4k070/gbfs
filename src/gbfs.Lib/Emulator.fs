namespace gbfs.Lib

open Cpu
open Memory
open Ppu
open Apu
open Joypad
open Timer
open Decoder


/// Resolve a CpuKind tag to its concrete CpuCore implementation.
module CpuImpl =
    let ofKind (kind: CpuKind) : CpuCore =
        match kind with
        | Native ->
            { Step = Decoder.step
              StepCycles = Decoder.stepWithCycles
              CreateState = Decoder.createState
              LoadRom = Decoder.loadRomToState }
        | WireLevel ->
            WireLevelCpu.core
module Emulator =


    // Serialized state — CpuKind is a DU tag (serializable), not a function record.
    type EmulatorState = {
        Cpu: Decoder.CpuState
        CpuKind: CpuKind
        FrameCount: int
        TotalCycles: int64
    }

    /// Resolve the CPU implementation for this state.
    let private implOf (state: EmulatorState) = CpuImpl.ofKind state.CpuKind

    // ============================================================
    // Lifecycle
    // ============================================================

    /// Create a new emulator state with the native F# SM83 CPU.
    let create () =
        let impl = CpuImpl.ofKind Native
        { Cpu = impl.CreateState()
          CpuKind = Native
          FrameCount = 0
          TotalCycles = 0L }

    /// Create a new emulator state with the specified CPU kind.
    let createWith (kind: CpuKind) =
        let impl = CpuImpl.ofKind kind
        { Cpu = impl.CreateState()
          CpuKind = kind
          FrameCount = 0
          TotalCycles = 0L }

    /// マシン種別 (DMG / CGB) を指定してエミュレータを作る。
    /// 実 CGB カートを動かすときは Memory.Cgb を渡す
    /// (カート側の CGB 対応はヘッダ 0x0143 bit7 で判定され、CGB モードが解禁される)
    let createWithMachine (machine: Memory.MachineMode) =
        { Cpu = Decoder.createStateFor machine ()
          CpuKind = Native
          FrameCount = 0
          TotalCycles = 0L }

    let loadRom (rom: byte array) (state: EmulatorState) =
        let cpu = (implOf state).LoadRom rom state.Cpu
        // CGB カートはブート ROM を実行しないので、その完了時点 (PC=0x0100) の状態を作る。
        // I/O とパレットは Memory.loadRom が設定する。ここでは「ブート ROM が使った時間」に
        // 相当する 2 つを合わせる。実測 (PyBoy, クリスタル JP):
        //   - DIV = 0xC7  (ブート ROM は約 64.2 フレーム = 約 4.51M サイクル走る)
        //   - LY  = 0x91 で VBlank 中にゲームへ渡す (ゲームはフレーム途中から始まる)
        // 位相は DIV の下位 8 bit (サイクル) まで特定できないため 0 とする (±256 サイクル)。
        let cpu =
            if cpu.Mem.CgbMode then
                // LY / STAT は PPU の状態とメモリ上の影 (Io.[0x44]/[0x41]) の両方を合わせる。
                // ゲームは ldh でメモリ側を読むため、影を直さないと最初の読み出しが 0 になる。
                let io = Array.copy cpu.Mem.Io
                io.[0x44] <- 0x91uy                                  // LY: VBlank 中
                io.[0x41] <- (io.[0x41] &&& 0xF8uy) ||| 0x01uy       // STAT: モード=VBlank, LYC フラグを落とす
                { cpu with
                    Timer = { cpu.Timer with InternalCounter = 0xC700us }
                    Ppu = { cpu.Ppu with Mode = Ppu.VBlank; LY = 0x91uy; Cycles = 0 }
                    Mem = { cpu.Mem with Io = io } }
            else cpu
        { state with Cpu = cpu }

    // ============================================================
    // Cartridge RAM (バッテリーバックアップ)
    // ============================================================

    /// カートリッジの外部 RAM (バッテリー付きカートなら .sav の保存対象)
    let getSaveRam (state: EmulatorState) : byte array = state.Cpu.Mem.ExtRam

    /// この ROM がバッテリーバックアップを持つか (ROM ヘッダ 0x0147)
    let hasBattery (state: EmulatorState) = state.Cpu.Mem.Mbc.HasBattery

    /// マッパー名 (ROM / MBC1 / MBC2 / MBC3 / MBC5)
    let getMapperName (state: EmulatorState) = mbcTypeName state.Cpu.Mem.Mbc.MbcType

    /// 外部 RAM を差し替える (ROM の RAM サイズに合わせて切り詰め / 0 埋め)
    let setSaveRam (data: byte array) (state: EmulatorState) =
        let mem = state.Cpu.Mem
        let ram = Array.zeroCreate mem.ExtRam.Length
        Array.blit data 0 ram 0 (min data.Length ram.Length)
        { state with Cpu = { state.Cpu with Mem = { mem with ExtRam = ram } } }

    /// ROM パスに対応する .sav のパス (拡張子だけ差し替え)
    let saveRamPath (romPath: string) =
        System.IO.Path.ChangeExtension(romPath, ".sav")

    /// ROM を読み込み、バッテリー付きカートなら隣接する .sav を復元する
    let loadRomWithSave (romPath: string) (state: EmulatorState) =
        let state = loadRom (System.IO.File.ReadAllBytes romPath) state
        let path = saveRamPath romPath
        if hasBattery state && System.IO.File.Exists path then
            setSaveRam (System.IO.File.ReadAllBytes path) state
        else state

    // ============================================================
    // State copy (分岐用)
    // ============================================================

    /// 状態を深くコピーする。同じ状態から別々の入力を試すときは必ずこれを通す。
    /// EmulatorState はレコードなので `{ s with ... }` は浅いコピーになり、
    /// RAM / VRAM / フレームバッファなどの配列は共有されたままになる。
    /// 共有したまま片方を runFrames すると、もう片方の中身も書き換わる (Issue #37)。
    let copy (state: EmulatorState) =
        let mem = state.Cpu.Mem
        let mem =
            { mem with
                Rom = Array.copy mem.Rom
                Vram = Array.copy mem.Vram
                ExtRam = Array.copy mem.ExtRam
                Wram = Array.copy mem.Wram
                Oam = Array.copy mem.Oam
                Io = Array.copy mem.Io
                BgPalette = Array.copy mem.BgPalette
                ObjPalette = Array.copy mem.ObjPalette
                Hram = Array.copy mem.Hram }
        let ppu = state.Cpu.Ppu
        let ppu =
            { ppu with
                FrameBuffer = Array.copy ppu.FrameBuffer
                RgbFrameBuffer = Array.copy ppu.RgbFrameBuffer
                BgColorIndex = Array.copy ppu.BgColorIndex
                BgTilePriority = Array.copy ppu.BgTilePriority }
        let apu = state.Cpu.Apu
        let apu = { apu with SampleBuffer = Array.copy apu.SampleBuffer }
        { state with Cpu = { state.Cpu with Mem = mem; Ppu = ppu; Apu = apu } }

    /// バッテリー付きカートの外部 RAM を .sav に書き出す。書き出したら true。
    let saveRam (romPath: string) (state: EmulatorState) =
        if hasBattery state then
            let path = saveRamPath romPath
            let data = getSaveRam state
            System.IO.File.WriteAllBytes(path, data)
            true
        else false

    let reset (state: EmulatorState) =
        // マシン種別は維持する (CGB のセッションが DMG に戻らないように)
        { state with
            Cpu = Decoder.createStateFor state.Cpu.Mem.Machine ()
            FrameCount = 0
            TotalCycles = 0L }

    // ============================================================
    // Execution
    // ============================================================

    /// Execute a single CPU step (one instruction or one HALT cycle)
    let step (state: EmulatorState) =
        let newCpu = (implOf state).Step state.Cpu
        { state with Cpu = newCpu }

    /// Run for one frame.
    /// 境界は **LY wrap (LY が 0 に戻る)**。ただし LCD off 中は wrap が起きないので、
    /// **70,224 PPU ドット**を上限にする (ドットは倍速時に CPU サイクルの半分)。
    /// ステップ数で数えると 1 フレームが実時間の 4〜5 倍になり、フレーム番号が実時間からずれる。
    let runFrame (state: EmulatorState) =
        let impl = implOf state
        let frameDots = 70224
        let mutable cpu = state.Cpu
        let mutable dots = 0
        let mutable total = state.TotalCycles
        let mutable finished = false

        while not finished do
            let oldLY = cpu.Ppu.LY
            let (next, cycles) = impl.StepCycles cpu
            cpu <- next
            total <- total + int64 cycles
            // 倍速時は CPU が 2 倍速いので、PPU が見るドットは半分
            let fast = cpu.Mem.CgbMode && (cpu.Mem.Io.[0x4D] &&& 0x80uy) <> 0uy
            dots <- dots + (if fast then cycles / 2 else cycles)
            // LCD off にすると LY が 0 に戻るので、それは frame 境界ではない (LCDC bit7 を見る)
            let lcdOn = (cpu.Mem.Io.[0x40] &&& 0x80uy) <> 0uy
            if (lcdOn && oldLY > 0uy && cpu.Ppu.LY = 0uy) || dots >= frameDots then
                finished <- true

        { state with
            Cpu = cpu
            FrameCount = state.FrameCount + 1
            TotalCycles = total }

    /// Run N frames
    let runFrames (count: int) (state: EmulatorState) =
        let mutable s = state
        for _ in 1..count do
            s <- runFrame s
        s

    // ============================================================
    // Input
    // ============================================================

    let pressButton (button: string) (state: EmulatorState) =
        let newJoypad = Joypad.pressButton button state.Cpu.Joypad
        { state with Cpu = { state.Cpu with Joypad = newJoypad } }

    let releaseButton (button: string) (state: EmulatorState) =
        let newJoypad = Joypad.releaseButton button state.Cpu.Joypad
        { state with Cpu = { state.Cpu with Joypad = newJoypad } }

    // ============================================================
    // Screen
    // ============================================================

    /// Get the raw frame buffer (160x144, values 0-3)
    let getFrameBuffer (state: EmulatorState) : byte array =
        state.Cpu.Ppu.FrameBuffer

    /// 実際の色 (RGB888、160 * 144 * 3 バイト) のフレームバッファ。CGB のカラー出力用 (Issue #19)
    let getRgbFrameBuffer (state: EmulatorState) : byte array =
        state.Cpu.Ppu.RgbFrameBuffer

    /// Get the screen as ASCII art (for MCP / text-based consumption)
    let getScreenAsText (state: EmulatorState) : string =
        let fb = state.Cpu.Ppu.FrameBuffer
        let sb = System.Text.StringBuilder()
        for y in 0..143 do
            for x in 0..159 do
                let pixel = fb.[y * 160 + x]
                let ch =
                    match pixel with
                    | 0uy -> ' '
                    | 1uy -> '.'
                    | 2uy -> 'o'
                    | _   -> '#'
                sb.Append(ch) |> ignore
            sb.AppendLine() |> ignore
        sb.ToString()

    // ============================================================
    // Audio
    // ============================================================

    /// Get audio samples (L/R interleaved float array)
    let getAudioBuffer (state: EmulatorState) : float array =
        let apu = state.Cpu.Apu
        if apu.SampleBufferPos > 0 then
            apu.SampleBuffer.[0..apu.SampleBufferPos - 1]
        else
            Array.empty

    /// Clear audio buffer after consuming samples
    let clearAudioBuffer (state: EmulatorState) : EmulatorState =
        let newApu = { state.Cpu.Apu with SampleBufferPos = 0 }
        { state with Cpu = { state.Cpu with Apu = newApu } }

    // ============================================================
    // State Inspection
    // ============================================================

    /// Get register values as a map
    let getRegisters (state: EmulatorState) : Map<string, uint16> =
        let regs = state.Cpu.Regs
        Map.ofList [
            "AF", regs.AF
            "BC", regs.BC
            "DE", regs.DE
            "HL", regs.HL
            "PC", regs.PC
            "SP", regs.SP
        ]

    /// Get CPU flags
    let getFlags (state: EmulatorState) : Map<string, bool> =
        let regs = state.Cpu.Regs
        Map.ofList [
            "Z", Cpu.isZ regs
            "N", Cpu.isN regs
            "H", Cpu.isH regs
            "C", Cpu.isC regs
        ]

    /// Read memory at address for given length
    let readMemory (addr: uint16) (length: int) (state: EmulatorState) : byte array =
        [| for i in 0..length-1 do
            Memory.read (addr + uint16 i) state.Cpu.Mem |]

    /// Write bytes to memory starting at address
    let writeMemory (addr: uint16) (data: byte array) (state: EmulatorState) : EmulatorState =
        let mutable mem = state.Cpu.Mem
        for i in 0..data.Length-1 do
            mem <- Memory.write (addr + uint16 i) data.[i] mem
        { state with Cpu = { state.Cpu with Mem = mem } }
