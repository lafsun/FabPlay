// Waves.fs
// Game 层：波次刷怪控制器（Spawn Director）。
//
// 纯 F#，Fable 可转译。
//
// 模型：一场游戏由若干 Wave 组成，每个 Wave 有多个 SpawnGroup，
// 每组在波开始后延迟 spawnAfter 秒，按 interval 间隔生成 count 个 'enemyKind。
// 波次之间有准备时间 prepTime；整波全部生成后可选等待所有敌人被清光再进入下一波。
// 系统不直接创建敌人，而是产出 SpawnEvent 列表，由业务层消费并真正实例化。

module FabPlay.Elmish.Waves

open FabPlay.Core
open FabPlay.Core.Math

/// 一组同类型敌人的生成指令。
[<NoEquality; NoComparison>]
type SpawnGroup<'enemyKind> = {
    /// 敌人类型标识。
    Kind: 'enemyKind
    /// 本波开始后延迟多久才开始生成这一组（秒）。
    SpawnAfter: float
    /// 同组内每个敌人的生成间隔（秒）。
    Interval: float
    /// 本组建几个。
    Count: int
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module SpawnGroup =

    let create kind count interval spawnAfter : SpawnGroup<'enemyKind> =
        { Kind = kind; Count = max 1 count; Interval = max 0.0 interval
          SpawnAfter = max 0.0 spawnAfter }

    /// 整组建完所需总时长。
    let duration (g: SpawnGroup<'enemyKind>) =
        g.SpawnAfter + float (max 0 (g.Count - 1)) * g.Interval

/// 一个波次。
[<NoEquality; NoComparison>]
type Wave<'enemyKind> = {
    /// 波次编号（从 1 开始，展示用）。
    Index: int
    /// 波开始前的准备时间（秒）。
    PrepTime: float
    /// 是否要求「所有敌人生成完毕且全部被清光」后才进入下一波。
    /// false 则最后一个敌人生成后等待 clearDelay 即进下一波（不管死活）。
    WaitForClear: bool
    /// WaitForClear=false 时，最后一个敌人生成后多久进入下一波。
    ClearDelay: float
    Groups: SpawnGroup<'enemyKind> list
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Wave =

    let create index groups : Wave<'enemyKind> =
        { Index = max 1 index; PrepTime = 3.0; WaitForClear = true
          ClearDelay = 0.0; Groups = groups }

    let withPrepTime t (w: Wave<'enemyKind>) = { w with PrepTime = max 0.0 t }
    let withWaitForClear b (w: Wave<'enemyKind>) = { w with WaitForClear = b }
    let withClearDelay d (w: Wave<'enemyKind>) = { w with ClearDelay = max 0.0 d }

    /// 本波总生成数量。
    let totalSpawns (w: Wave<'enemyKind>) =
        w.Groups |> List.sumBy (fun g -> g.Count)

    /// 本波从开始到最后一个敌人生成所需时长（取所有组最大值）。
    let spawnDuration (w: Wave<'enemyKind>) =
        match w.Groups with
        | [] -> 0.0
        | gs -> gs |> List.map SpawnGroup.duration |> List.max

/// 生成事件：在某时刻应生成某类型敌人。
[<Struct>]
type SpawnEvent<'enemyKind> = {
    WaveIndex: int
    Kind: 'enemyKind
    /// 该事件在整波时间轴上的触发时刻（秒，相对波开始）。
    At: float
}

/// 波次控制器运行阶段。
type WavePhase =
    /// 波次准备倒计时（尚未开始生成）。
    | Prep
    /// 正在生成敌人。
    | Spawning
    /// 已全部生成，等待清场（WaitForClear）或等待 clearDelay。
    | WaitingClear
    /// 全部波次完成。
    | Finished

/// 波次系统（不可变）。
[<NoEquality; NoComparison>]
type WaveSystem<'enemyKind when 'enemyKind: equality> = {
    Waves: Wave<'enemyKind> list
    /// 当前波序号（0-based 索引到 Waves）。
    Cursor: int
    /// 当前波内已过时间（秒）。
    WaveTime: float
    Phase: WavePhase
    /// 当前波已生成的敌人数。
    Spawned: int
    /// 当前波已被消灭/移除的敌人数（由业务层通过 reportCleared 报告）。
    Cleared: int
    /// WaitingClear 阶段计时器。
    WaitTimer: float
    /// 已被消费（产出）的生成事件总数，用于跨帧去重。
    EventsEmitted: int
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module WaveSystem =

    /// 从一组波次创建控制器，从第 0 波的 Prep 阶段开始。
    let create (waves: Wave<'enemyKind> list) =
        { Waves = waves; Cursor = 0; WaveTime = 0.0; Phase = Prep
          Spawned = 0; Cleared = 0; WaitTimer = 0.0; EventsEmitted = 0 }

    /// 当前波（若有）。
    let currentWave (sys: WaveSystem<'enemyKind>) = List.tryItem sys.Cursor sys.Waves

    /// 当前波序号（1-based，展示用），无波次返回 0。
    let currentIndex (sys: WaveSystem<'enemyKind>) =
        match currentWave sys with Some w -> w.Index | None -> 0

    let phase (sys: WaveSystem<'enemyKind>) = sys.Phase

    /// 准备阶段剩余时间。
    let prepRemaining (sys: WaveSystem<'enemyKind>) =
        match currentWave sys, sys.Phase with
        | Some w, Prep -> max 0.0 (w.PrepTime - sys.WaveTime)
        | _ -> 0.0

    /// 当前波总敌人数。
    let totalInWave (sys: WaveSystem<'enemyKind>) =
        currentWave sys |> Option.map Wave.totalSpawns |> Option.defaultValue 0

    /// 当前波存活敌人数 = 已生成 - 已清除。
    let aliveInWave (sys: WaveSystem<'enemyKind>) = sys.Spawned - sys.Cleared

    /// 业务层在敌人被消灭/移除时调用，增加清除计数。
    let reportCleared count (sys: WaveSystem<'enemyKind>) =
        { sys with Cleared = sys.Cleared + max 0 count }

    /// 把波内时间轴展开成 (序号, 时刻, Kind) 列表并按时刻升序。
    let private expandTimeline (w: Wave<'enemyKind>) =
        w.Groups
        |> List.collect (fun g ->
            [ for i in 0 .. g.Count - 1 ->
                (i, g.SpawnAfter + float i * g.Interval, g.Kind) ])
        |> List.sortBy (fun (_, at, _) -> at)

    /// 推进时间。返回 (新系统, 本帧产生的生成事件列表, 是否刚进入新波)。
    let step (dt: float) (sys: WaveSystem<'enemyKind>)
             : WaveSystem<'enemyKind> * SpawnEvent<'enemyKind> list * bool =
        match currentWave sys with
        | None ->
            { sys with Phase = Finished }, [], false
        | Some wave ->
            match sys.Phase with
            | Finished -> sys, [], false
            | Prep ->
                let t = sys.WaveTime + dt
                if t >= wave.PrepTime then
                    // 进入 Spawning，WaveTime 从 0 开始（生成时间轴相对波开始）
                    { sys with Phase = Spawning; WaveTime = 0.0
                               Spawned = 0; Cleared = 0; EventsEmitted = 0 },
                    [], true
                else
                    { sys with WaveTime = t }, [], false
            | Spawning ->
                let t = sys.WaveTime + dt
                let timeline = expandTimeline wave
                let total = timeline.Length
                // 找出 At <= t 但尚未 emit 的事件（按 EventsEmitted 计数）
                let dueCount =
                    timeline |> List.takeWhile (fun (_, at, _) -> at <= t) |> List.length
                let newCount = dueCount - sys.EventsEmitted
                let events =
                    if newCount > 0 then
                        timeline
                        |> List.skip sys.EventsEmitted
                        |> List.take newCount
                        |> List.map (fun (_, at, kind) ->
                            { WaveIndex = wave.Index; Kind = kind; At = at })
                    else []
                let nowSpawned = sys.EventsEmitted + newCount
                if dueCount >= total then
                    // 全部生成完
                    let phase = if wave.WaitForClear then WaitingClear else WaitingClear
                    { sys with Phase = phase; WaveTime = t
                               Spawned = total; EventsEmitted = total
                               WaitTimer = if wave.WaitForClear then 0.0 else wave.ClearDelay },
                    events, false
                else
                    { sys with WaveTime = t; Spawned = nowSpawned; EventsEmitted = dueCount },
                    events, false
            | WaitingClear ->
                if wave.WaitForClear then
                    if sys.Cleared >= sys.Spawned then
                        // 进入下一波
                        let next = sys.Cursor + 1
                        { sys with Cursor = next; WaveTime = 0.0; Phase = Prep
                                   Spawned = 0; Cleared = 0; EventsEmitted = 0 },
                        [], (next < sys.Waves.Length)
                    else sys, [], false
                else
                    let t = sys.WaitTimer + dt
                    if t >= wave.ClearDelay then
                        let next = sys.Cursor + 1
                        { sys with Cursor = next; WaveTime = 0.0; Phase = Prep
                                   Spawned = 0; Cleared = 0; EventsEmitted = 0; WaitTimer = 0.0 },
                        [], (next < sys.Waves.Length)
                    else { sys with WaitTimer = t }, [], false
