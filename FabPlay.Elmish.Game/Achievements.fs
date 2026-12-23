// Achievements.fs
// Game 层：成就 / 统计系统。
//
// 纯 F#，Fable 可转译，数据可 JSON 序列化用于存档。
//
// 模型：
//   * StatKey：统计项标识（如 "kills"、"coins"、"maxWave"），用 Map 累积数值；
//   * AchievementDef：一个成就 = Id + 名称 + 描述 + 对当前统计的解锁判定 predicate；
//   * AchievementState：每个成就是 Locked/Unlocked(解锁时间)。
// 业务层在关键事件处调 addStat，或直接 setStat，系统自动检测并解锁满足条件的成就，
// 产出「本帧新解锁成就列表」供弹提示/播放音效。

module FabPlay.Elmish.Achievements

open FabPlay.Core

/// 统计值：用 float 统一表示（计数、累计距离、最高分都能装；整型计数按需 int 强转）。
type StatSet = Map<string, float>

/// 一个成就定义。
[<NoEquality; NoComparison>]
type AchievementDef = {
    Id: string
    Name: string
    Description: string
    /// 返回 true 表示应解锁。输入当前全部统计。
    UnlockWhen: StatSet -> bool
    /// 是否为隐藏成就（解锁前不展示描述）。
    Hidden: bool
}

/// 成就的解锁状态。
type AchievementStatus =
    | Locked
    | Unlocked of unlockedAtTick: uint64

/// 成就系统（不可变）。
[<NoEquality; NoComparison>]
type AchievementSystem = {
    Defs: Map<string, AchievementDef>
    Stats: StatSet
    Status: Map<string, AchievementStatus>
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module AchievementDef =

    let create id name desc (unlockWhen: StatSet -> bool) : AchievementDef =
        { Id = id; Name = name; Description = desc; UnlockWhen = unlockWhen; Hidden = false }

    let hidden (d: AchievementDef) = { d with Hidden = true }

    /// 便捷构造：某统计 >= target 时解锁。
    let statAtLeast id name desc statKey target =
        create id name desc (fun stats ->
            match Map.tryFind statKey stats with
            | Some v -> v >= target
            | None -> false)

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module AchievementSystem =

    let empty : AchievementSystem =
        { Defs = Map.empty; Stats = Map.empty; Status = Map.empty }

    /// 注册一个成就定义（初始锁定）。
    let register (def: AchievementDef) (sys: AchievementSystem) =
        { sys with
            Defs = Map.add def.Id def sys.Defs
            Status = match Map.containsKey def.Id sys.Status with
                     | true -> sys.Status
                     | false -> Map.add def.Id Locked sys.Status }

    /// 批量注册。
    let registerMany (defs: AchievementDef seq) (sys: AchievementSystem) =
        (sys, defs) ||> Seq.fold (fun s d -> register d s)

    // ---------- 统计 ----------

    let getStat key (sys: AchievementSystem) =
        Map.tryFind key sys.Stats |> Option.defaultValue 0.0

    let hasStat key (sys: AchievementSystem) = Map.containsKey key sys.Stats

    /// 直接设置某统计的值（不低于 0）。
    let setStat key value (sys: AchievementSystem) =
        { sys with Stats = Map.add key (max 0.0 value) sys.Stats }

    /// 给某统计增量（delta 可负，但结果不会低于 0）。
    let addStat key delta (sys: AchievementSystem) =
        let cur = getStat key sys
        { sys with Stats = Map.add key (max 0.0 (cur + delta)) sys.Stats }

    /// 取最大值更新（用于最高分这类）。
    let setMaxStat key value (sys: AchievementSystem) =
        let cur = getStat key sys
        { sys with Stats = Map.add key (max cur value) sys.Stats }

    /// 原子地：若 statKey 自增后达到或超过 target，则解锁成就 id。
    /// 本模块的 addStat 已会触发通用判定，此函数用于「计数 + 成就强绑定」的语义糖。
    let incrementAndCheck key delta (sys: AchievementSystem) =
        addStat key delta sys

    /// 替换全部统计（读档用）。
    let withStats stats (sys: AchievementSystem) = { sys with Stats = stats }

    // ---------- 成就状态 ----------

    let isUnlocked id (sys: AchievementSystem) =
        match Map.tryFind id sys.Status with
        | Some (Unlocked _) -> true
        | _ -> false

    let status id (sys: AchievementSystem) =
        Map.tryFind id sys.Status |> Option.defaultValue Locked

    let allDefs (sys: AchievementSystem) =
        sys.Defs |> Map.toList |> List.map snd

    let unlockedCount (sys: AchievementSystem) =
        sys.Status |> Map.fold (fun acc _ s -> match s with Unlocked _ -> acc + 1 | _ -> acc) 0

    let totalCount (sys: AchievementSystem) = sys.Defs.Count

    /// 进度 0..1。
    let progress (sys: AchievementSystem) =
        if sys.Defs.Count = 0 then 1.0
        else float (unlockedCount sys) / float sys.Defs.Count

    // ---------- 核心：检查解锁 ----------

    /// 依据当前统计检查所有「仍锁定」的成就，解锁满足条件者。
    /// 返回 (新系统, 本帧新解锁的成就定义列表)，时间戳用于记录解锁时刻。
    let evaluate (tick: uint64) (sys: AchievementSystem)
                 : AchievementSystem * AchievementDef list =
        ((sys, []), sys.Defs)
        ||> Map.fold (fun (s, unlocked) id def ->
            match Map.tryFind id s.Status with
            | Some (Unlocked _) -> s, unlocked
            | _ ->
                if def.UnlockWhen s.Stats then
                    let s2 = { s with Status = Map.add id (Unlocked tick) s.Status }
                    s2, def :: unlocked
                else s, unlocked)
        |> fun (s, unlocked) -> s, List.rev unlocked

    /// 设置统计后立即检查解锁（常用组合）。
    /// 返回 (新系统, 新解锁列表)。
    let setStatAndCheck tick key value sys =
        sys |> setStat key value |> evaluate tick

    /// 增量统计后立即检查解锁。
    let addStatAndCheck tick key delta sys =
        sys |> addStat key delta |> evaluate tick

    /// 取最大值后立即检查解锁。
    let setMaxStatAndCheck tick key value sys =
        sys |> setMaxStat key value |> evaluate tick

    // ---------- 存档 ----------

    /// 导出可序列化的存档数据（统计 + 各成就解锁状态/时刻）。
    let toSaveData (sys: AchievementSystem) =
        let unlocked =
            sys.Status
            |> Map.toList
            |> List.choose (fun (id, st) ->
                match st with
                | Unlocked t -> Some (id, t)
                | Locked -> None)
            |> Map.ofList
        sys.Stats, unlocked

    /// 从存档数据恢复（defs 需先 register 好）。已解锁的成就标记为 Unlocked。
    let fromSaveData (stats: StatSet) (unlocked: Map<string, uint64>) (sys: AchievementSystem) =
        let status =
            (sys.Status, unlocked) ||> Map.fold (fun st id t ->
                if Map.containsKey id sys.Defs then Map.add id (Unlocked t) st
                else st)
        { sys with Stats = stats; Status = status }
