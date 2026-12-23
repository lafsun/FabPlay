// Replay.fs
// Core 层：确定性回放 / 输入记录。
//
// 纯 F# 零依赖，Fable 可转译。
//
// 用途：把每帧的外部输入（按键、触控、随机数种子等）连同帧号记录下来，
// 之后按相同帧步长重放，即可复现整局过程（用于回放、录像、复盘、反作弊、断线重连）。
//
// 约定：游戏必须是「帧步进 + 确定性」的——同样的 (上一状态, 本帧输入, 固定 dt)
// 必然得到同样的下一状态。本模块只负责记录与喂入，不替你保证确定性。
//
// 时间线用逻辑帧号 tick（uint64），而非墙上时钟。录制时每调一次 recordFrame 推进一帧；
// 回放时每调一次 nextFrame 取出该帧输入。

namespace FabPlay.Core

/// 一帧的输入包：帧号 + 该帧发生的输入事件列表。
type FrameInput<'input> = {
    Tick: uint64
    Inputs: 'input list
}

/// 一份回放记录：起始帧号 + 逐帧输入（按 Tick 升序）。
/// 可被序列化（Fable 下普通 JS 数组/对象，JSON 友好）。
type ReplayLog<'input> = {
    StartTick: uint64
    Frames: FrameInput<'input> list
}

/// 录制器状态（不可变）：累积帧，结束时产出 ReplayLog。
[<NoEquality; NoComparison>]
type Recorder<'input> = {
    StartTick: uint64
    Accumulated: FrameInput<'input> list
}

/// 回放器状态（不可变）：指向日志中某一帧。
[<NoEquality; NoComparison>]
type Playback<'input> = {
    Log: ReplayLog<'input>
    /// 当前游标：已消费到的帧序号（在 Frames 中的索引）。
    Cursor: int
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module ReplayLog =

    let empty startTick : ReplayLog<'input> =
        { StartTick = startTick; Frames = [] }

    /// 日志覆盖的逻辑帧数。
    let length (log: ReplayLog<'input>) = log.Frames.Length

    /// 日志最后一帧的帧号（空日志返回 StartTick）。
    let endTick (log: ReplayLog<'input>) =
        match log.Frames with
        | [] -> log.StartTick
        | frames -> (List.last frames).Tick

    /// 取第 i 帧（按存储顺序）。越界返回 None。
    let tryFrame index (log: ReplayLog<'input>) =
        List.tryItem index log.Frames

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Recorder =

    /// 从给定起始帧号开始录制。
    let start startTick : Recorder<'input> =
        { StartTick = startTick; Accumulated = [] }

    /// 记录一帧输入。tick 必须单调递增，否则返回 None（调用方逻辑错误）。
    /// 允许多次记录同一 tick 的输入包吗？这里要求严格递增；同帧多个事件应放进同一 Inputs 列表。
    let recordFrame (tick: uint64) (inputs: 'input list) (r: Recorder<'input>) : Recorder<'input> option =
        match r.Accumulated with
        | prev :: _ when tick <= prev.Tick -> None
        | _ ->
            Some { r with Accumulated = { Tick = tick; Inputs = inputs } :: r.Accumulated }

    /// 便捷：在当前末帧 tick+1 记录一帧。
    let recordNext (inputs: 'input list) (r: Recorder<'input>) : Recorder<'input> =
        let nextTick =
            match r.Accumulated with
            | [] -> r.StartTick
            | last :: _ -> last.Tick + 1UL
        { r with Accumulated = { Tick = nextTick; Inputs = inputs } :: r.Accumulated }

    /// 已录制帧数。
    let frameCount (r: Recorder<'input>) = r.Accumulated.Length

    /// 结束录制，产出 ReplayLog（帧按时间升序）。
    let finish (r: Recorder<'input>) : ReplayLog<'input> =
        { StartTick = r.StartTick; Frames = List.rev r.Accumulated }

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Playback =

    /// 从日志起点开始回放。
    let beginPlay (log: ReplayLog<'input>) : Playback<'input> =
        { Log = log; Cursor = 0 }

    /// 是否还有未播放的帧。
    let hasNext (p: Playback<'input>) = p.Cursor < p.Log.Frames.Length

    /// 当前游标对应的帧（不推进）。
    let current (p: Playback<'input>) : FrameInput<'input> option =
        List.tryItem p.Cursor p.Log.Frames

    /// 取出下一帧输入并推进游标。返回 (输入列表, 新回放器)；没有更多帧返回 None。
    let nextFrame (p: Playback<'input>) : ('input list * Playback<'input>) option =
        match List.tryItem p.Cursor p.Log.Frames with
        | None -> None
        | Some frame -> Some (frame.Inputs, { p with Cursor = p.Cursor + 1 })

    /// 跳到指定游标位置（用于快进/拖动进度条）。会钳制到 [0, length]。
    let seekTo index (p: Playback<'input>) : Playback<'input> =
        let clamped = max 0 (min index p.Log.Frames.Length)
        { p with Cursor = clamped }

    /// 回放进度 [0,1]。
    let progress (p: Playback<'input>) =
        if p.Log.Frames.Length = 0 then 1.0
        else float p.Cursor / float p.Log.Frames.Length

    /// 当前已播放到的帧号（游标前一帧的 Tick）；尚未开始返回 StartTick。
    let currentTick (p: Playback<'input>) =
        if p.Cursor = 0 then p.Log.StartTick
        else p.Log.Frames.[p.Cursor - 1].Tick

/// 周期性状态快照日志：每 interval 帧保存一份完整状态，配合 ReplayLog
/// 可从最近的快照点开始重放少量帧，快速 seek 到任意位置。
[<NoEquality; NoComparison>]
type SnapshotLog<'state> = {
    Interval: uint64
    Entries: (uint64 * 'state) list
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module SnapshotLog =

    /// 创建空快照日志。interval 为快照间隔（逻辑帧，必须 > 0）。
    let create interval : SnapshotLog<'state> =
        { Interval = max 1UL interval; Entries = [] }

    /// 记录一个 tick 的状态；仅在 tick 是 interval 整数倍时落盘。
    let maybeRecord (tick: uint64) (state: 'state) (log: SnapshotLog<'state>) : SnapshotLog<'state> =
        if tick % log.Interval = 0UL then
            { log with Entries = (tick, state) :: log.Entries }
        else log

    /// 直接写入一个快照（不检查 tick 对齐），用于录制初始状态。
    let forceRecord (tick: uint64) (state: 'state) (log: SnapshotLog<'state>) : SnapshotLog<'state> =
        { log with Entries = (tick, state) :: log.Entries }

    /// 已保存的快照数。
    let count (log: SnapshotLog<'state>) = log.Entries.Length

    /// 找到 <= tick 的最近快照（含起始点）。无则返回 None。
    let latestBefore (tick: uint64) (log: SnapshotLog<'state>) : (uint64 * 'state) option =
        log.Entries
        |> List.filter (fun (t, _) -> t <= tick)
        |> List.tryLast

    /// 清空日志。
    let clear (log: SnapshotLog<'state>) = { log with Entries = [] }

    /// 给定输入日志、初始状态、步进函数 step(state, inputs)->state，
    /// 从 nearest snapshot 开始重放到目标 tick，返回该 tick 的状态。
    /// 没有任何快照时从初始状态开始；目标 tick 超出日志范围则返回最近可达状态。
    let restoreAt (initialState: 'state)
                  (step: 'state -> 'input list -> 'state)
                  (targetTick: uint64)
                  (inputs: ReplayLog<'input>)
                  (snapshots: SnapshotLog<'state>)
                  : 'state =
        let startTick, startState =
            match latestBefore targetTick snapshots with
            | Some (t, s) -> t, s
            | None -> inputs.StartTick, initialState
        // 从 startTick 的下一帧开始重放到 targetTick
        ((startState, false), inputs.Frames)
        ||> List.fold (fun (state, started) frame ->
            let shouldStart = frame.Tick > startTick
            if not shouldStart then state, false
            elif frame.Tick > targetTick then state, true
            else step state frame.Inputs, true)
        |> fst

