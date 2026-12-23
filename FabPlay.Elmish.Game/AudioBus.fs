// AudioBus.fs
// Game 层：音频事件总线。
//
// 纯 F#，Fable 可转译，不直接依赖任何平台音频 API。
//
// 动机：游戏逻辑（Core/Game 层）不应直接调用 wx.createInnerAudioContext / 抖音 Audio / Web Audio，
// 否则无法跨端、不可测试、无法回放。AudioBus 是一条不可变命令队列：
// 逻辑层产出 AudioCmd（播放音效/播放背景音乐/停止/设音量/静音），
// 平台层每帧 drain 取出命令并翻译成具体平台调用。
// 这使音频也能纳入确定性录制（命令是普通数据，可序列化进 ReplayLog）。

module FabPlay.Elmish.AudioBus

open FabPlay.Core.Math

/// 一条音频命令（普通数据，可序列化、可记录进回放）。
type AudioCmd<'sfx, 'bgm> =
    /// 播放一次性音效。
    | PlaySfx of sfx: 'sfx
    /// 播放/切换背景音乐（loop=true）。
    | PlayBgm of bgm: 'bgm * loop: bool
    /// 停止背景音乐。
    | StopBgm
    /// 暂停所有音频。
    | PauseAll
    /// 恢复所有音频。
    | ResumeAll
    /// 设置音效通道音量 [0,1]。
    | SetSfxVolume of volume: float
    /// 设置背景音乐通道音量 [0,1]。
    | SetBgmVolume of volume: float
    /// 全局静音/取消静音。
    | SetMuted of muted: bool

/// 音频总线（不可变）：累积命令 + 当前音量/静音状态。
/// 泛型 'sfx/'bgm 通常是枚举或字符串标识，由平台层映射到具体资源。
[<NoEquality; NoComparison>]
type AudioBus<'sfx, 'bgm when 'sfx: comparison and 'bgm: comparison> = {
    Pending: AudioCmd<'sfx, 'bgm> list
    SfxVolume: float
    BgmVolume: float
    Muted: bool
    /// 限频：每个 sfx 两次播放的最小间隔（秒），防止同一音效在一帧内狂响。
    SfxCooldown: float
    /// 最近一次播放各 sfx 的时间戳（相对总线自己的时间，秒）。
    LastSfx: Map<'sfx, float>
    /// 总线累计时间（秒），由 step 推进。
    Time: float
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module AudioBus =

    let empty : AudioBus<'sfx, 'bgm> =
        { Pending = []; SfxVolume = 1.0; BgmVolume = 1.0; Muted = false
          SfxCooldown = 0.0; LastSfx = Map.empty; Time = 0.0 }

    /// 设置音效限频间隔（秒）。
    let withSfxCooldown seconds (bus: AudioBus<'sfx, 'bgm>) =
        { bus with SfxCooldown = max 0.0 seconds }

    /// 设置初始音效音量。
    let withSfxVolume v (bus: AudioBus<'sfx, 'bgm>) =
        { bus with SfxVolume = clamp01 v }

    /// 设置初始背景音乐音量。
    let withBgmVolume v (bus: AudioBus<'sfx, 'bgm>) =
        { bus with BgmVolume = clamp01 v }

    let isMuted (bus: AudioBus<'sfx, 'bgm>) = bus.Muted
    let sfxVolume (bus: AudioBus<'sfx, 'bgm>) = bus.SfxVolume
    let bgmVolume (bus: AudioBus<'sfx, 'bgm>) = bus.BgmVolume

    /// 入队一条原始命令（不做限频/静音过滤）。
    let enqueue (cmd: AudioCmd<'sfx, 'bgm>) (bus: AudioBus<'sfx, 'bgm>) =
        match cmd with
        | SetSfxVolume v -> { bus with SfxVolume = clamp01 v; Pending = cmd :: bus.Pending }
        | SetBgmVolume v -> { bus with BgmVolume = clamp01 v; Pending = cmd :: bus.Pending }
        | SetMuted m -> { bus with Muted = m; Pending = cmd :: bus.Pending }
        | _ -> { bus with Pending = cmd :: bus.Pending }

    /// 请求播放一个音效：静音时直接丢弃；在限频窗口内则丢弃。
    let playSfx (sfx: 'sfx) (bus: AudioBus<'sfx, 'bgm>) =
        if bus.Muted then bus
        elif bus.SfxCooldown > 0.0 then
            match Map.tryFind sfx bus.LastSfx with
            | Some last when bus.Time - last < bus.SfxCooldown -> bus
            | _ ->
                { bus with Pending = PlaySfx sfx :: bus.Pending
                           LastSfx = Map.add sfx bus.Time bus.LastSfx }
        else
            { bus with Pending = PlaySfx sfx :: bus.Pending
                       LastSfx = Map.add sfx bus.Time bus.LastSfx }

    /// 请求播放背景音乐。
    let playBgm (bgm: 'bgm) (loop: bool) (bus: AudioBus<'sfx, 'bgm>) =
        enqueue (PlayBgm (bgm, loop)) bus

    let stopBgm (bus: AudioBus<'sfx, 'bgm>) = enqueue StopBgm bus
    let pauseAll (bus: AudioBus<'sfx, 'bgm>) = enqueue PauseAll bus
    let resumeAll (bus: AudioBus<'sfx, 'bgm>) = enqueue ResumeAll bus
    let setMuted muted (bus: AudioBus<'sfx, 'bgm>) = enqueue (SetMuted muted) bus
    let setSfxVolume v (bus: AudioBus<'sfx, 'bgm>) = enqueue (SetSfxVolume v) bus
    let setBgmVolume v (bus: AudioBus<'sfx, 'bgm>) = enqueue (SetBgmVolume v) bus

    /// 推进时间（用于音效限频计时）。
    let step (dt: float) (bus: AudioBus<'sfx, 'bgm>) =
        { bus with Time = bus.Time + max 0.0 dt }

    /// 取出所有待处理命令（按入队顺序）并清空队列。
    /// 返回 (命令列表, 新总线)。平台层遍历命令执行实际播放。
    let drain (bus: AudioBus<'sfx, 'bgm>) : AudioCmd<'sfx, 'bgm> list * AudioBus<'sfx, 'bgm> =
        let cmds = List.rev bus.Pending
        cmds, { bus with Pending = [] }

    /// 当前是否有待处理命令。
    let hasPending (bus: AudioBus<'sfx, 'bgm>) = not bus.Pending.IsEmpty
