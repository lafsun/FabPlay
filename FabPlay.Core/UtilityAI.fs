// UtilityAI.fs
// Core 层：效用 AI（Utility AI）——基于打分的行为选择。
//
// 纯 F# 零依赖，Fable 可转译，无 DOM 依赖。
//
// 核心模型：
//   * Consideration（考虑器）：对当前上下文打一个 [0,1] 的分。
//   * UtilityAction（行为）：拥有若干考虑器；行为的最终效用 = 各考虑器分数的组合。
//   * UtilityAi：一组行为 + 一个选择策略（最高/加权随机）+ 最小阈值。
//
// 与行为树/FSM 的区别：效用 AI 不固定控制流，而是「每帧给每个行为打分，选最高分」，
// 适合 NPC 决策（空闲/追击/攻击/逃跑）、难度自适应、AI 导演等。

namespace FabPlay.Core

open FabPlay.Core.Math

/// 一个考虑器：名称 + 评分函数（输入上下文，输出 [0,1]）。
[<NoEquality; NoComparison>]
type Consideration<'ctx> = {
    Name: string
    Score: 'ctx -> float
}

/// 多个考虑器分数如何组合成行为的单一效用。
type ScoreAggregation =
    /// 各分数相乘（任一为 0 则整体为 0；多数 <1 时惩罚明显）。
    | Multiply
    /// 取平均。
    | Average
    /// 取最小值（短板效应）。
    | Min
    /// 取最大值。
    | Max

/// 一个可执行的效用行为。
[<NoEquality; NoComparison>]
type UtilityAction<'ctx, 'msg> = {
    Id: string
    Considerations: Consideration<'ctx> list
    Aggregation: ScoreAggregation
    /// 执行该行为：消费上下文，返回 (更新后的上下文, 产出的消息)。
    /// 仅在该行为被选中时由 tick 调用。
    Execute: 'ctx -> 'ctx * 'msg list
}

/// 选中行为时的平局处理策略。
type SelectionTieBreak =
    /// 取最高分；并列时取列表中靠前的。
    | First
    /// 在所有并列最高分中按给定随机源均匀选取（随机源注入，确定性可控）。
    | Random of (unit -> int)

/// 效用 AI 选择器（不可变）。
[<NoEquality; NoComparison>]
type UtilityAi<'ctx, 'msg when 'ctx: equality> = {
    Actions: UtilityAction<'ctx, 'msg> list
    /// 低于该阈值的分数视为「不值得执行」，此时不选任何行为。
    MinScore: float
    TieBreak: SelectionTieBreak
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Consideration =

    /// 创建一个考虑器。
    let create name (score: 'ctx -> float) : Consideration<'ctx> =
        { Name = name; Score = score }

    /// 创建一个总是返回 1 的常量考虑器（占位/恒真）。
    let always name : Consideration<'ctx> = create name (fun _ -> 1.0)

    /// 把 [0,1] 分数通过一个响应曲线变换。curve 接收原始 [0,1] 返回新的 [0,1]。
    let withCurve (curve: float -> float) (c: Consideration<'ctx>) : Consideration<'ctx> =
        { c with Score = fun ctx -> curve (c.Score ctx) }

    /// 用线性映射把原始数值范围 [min,max] 归一化到 [0,1]（越界自动钳制）。
    let fromRange name min max (select: 'ctx -> float) : Consideration<'ctx> =
        let range = max - min
        create name (fun ctx ->
            let v = select ctx
            if range <= 0.0 then 0.0
            else clamp01 ((v - min) / range))

    /// 当布尔条件为真返回 1，否则返回 0。
    let fromBool name (pred: 'ctx -> bool) : Consideration<'ctx> =
        create name (fun ctx -> if pred ctx then 1.0 else 0.0)

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module UtilityAction =

    /// 创建一个行为（默认聚合方式为 Multiply）。
    let create id (execute: 'ctx -> 'ctx * 'msg list) : UtilityAction<'ctx, 'msg> =
        { Id = id; Considerations = []; Aggregation = Multiply; Execute = execute }

    /// 添加一个考虑器。
    let withConsideration (c: Consideration<'ctx>) (a: UtilityAction<'ctx, 'msg>) =
        { a with Considerations = c :: a.Considerations }

    /// 批量添加考虑器。
    let withConsiderations (cs: Consideration<'ctx> list) (a: UtilityAction<'ctx, 'msg>) =
        { a with Considerations = a.Considerations @ cs }

    /// 设置分数聚合方式。
    let withAggregation agg (a: UtilityAction<'ctx, 'msg>) =
        { a with Aggregation = agg }

    /// 计算该行为对当前上下文的最终效用分。
    let score (ctx: 'ctx) (a: UtilityAction<'ctx, 'msg>) : float =
        match a.Considerations with
        | [] -> 0.0
        | cs ->
            match a.Aggregation with
            | Multiply -> cs |> List.fold (fun acc c -> acc * c.Score ctx) 1.0
            | Average -> cs |> List.averageBy (fun c -> c.Score ctx)
            | Min -> cs |> List.map (fun c -> c.Score ctx) |> List.min
            | Max -> cs |> List.map (fun c -> c.Score ctx) |> List.max

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module UtilityAi =

    /// 创建一个空选择器。
    let empty<'ctx, 'msg when 'ctx: equality> : UtilityAi<'ctx, 'msg> =
        { Actions = []; MinScore = 0.0; TieBreak = First }

    /// 添加一个行为。
    let addAction (a: UtilityAction<'ctx, 'msg>) (ai: UtilityAi<'ctx, 'msg>) =
        { ai with Actions = a :: ai.Actions }

    /// 批量添加行为。
    let withActions (acts: UtilityAction<'ctx, 'msg> list) (ai: UtilityAi<'ctx, 'msg>) =
        { ai with Actions = ai.Actions @ acts }

    /// 设置最低效用阈值（低于它不执行任何行为）。
    let withMinScore minScore (ai: UtilityAi<'ctx, 'msg>) =
        { ai with MinScore = minScore }

    /// 设置平局策略。
    let withTieBreak tie (ai: UtilityAi<'ctx, 'msg>) =
        { ai with TieBreak = tie }

    /// 为每个行为计算 (action, score)，按分数降序返回（供调试/可视化）。
    let rank (ctx: 'ctx) (ai: UtilityAi<'ctx, 'msg>) : (UtilityAction<'ctx, 'msg> * float) list =
        ai.Actions
        |> List.map (fun a -> a, UtilityAction.score ctx a)
        |> List.sortByDescending snd

    /// 选出当前应执行的行为（不执行）。返回 (行为, 分数)，没有合格行为返回 None。
    let choose (ctx: 'ctx) (ai: UtilityAi<'ctx, 'msg>) : (UtilityAction<'ctx, 'msg> * float) option =
        let ranked = rank ctx ai
        match ranked with
        | [] -> None
        | (top, topScore) :: _ when topScore < ai.MinScore -> None
        | (top, topScore) :: rest ->
            let tied = (top, topScore) :: List.takeWhile (fun (_, s) -> s >= topScore - epsilon) rest
            match ai.TieBreak with
            | First -> Some (top, topScore)
            | Random rng ->
                let pick = rng () % tied.Length
                Some tied.[if pick < 0 then 0 else pick]

    /// 推进一帧：选出最高分行为并执行它；没有合格行为时上下文不变、无消息。
    /// 返回 (新上下文, 被选中行为的 id option, 产出的消息)。
    let tick (ctx: 'ctx) (ai: UtilityAi<'ctx, 'msg>) : 'ctx * string option * 'msg list =
        match choose ctx ai with
        | None -> ctx, None, []
        | Some (action, _) ->
            let newCtx, msgs = action.Execute ctx
            newCtx, Some action.Id, msgs
