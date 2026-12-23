// Goap.fs
// Core 层：目标导向行动计划（GOAP）规划器。
//
// 纯 F# 零依赖，Fable 可转译。
//
// 模型：
//   * 世界状态 WorldState<'key,'value> 是一个不可变 Map（典型用 string * bool/int）。
//   * GoapAction：一个可执行动作，带 Cost（代价）、Preconditions（前置条件子集）、
//     Effects（效果：把这些键值写入/覆盖到世界状态）。
//   * Goal：目标状态需要满足的键值子集（未列出的键不关心）。
//   * plan：从初始状态出发，用 A* 在「状态图」上搜索一条动作序列，
//     使最终状态包含目标的所有键值。返回动作 Id 列表（按执行顺序），不可达为 None。
//
// 与 FSM/行为树/效用 AI 互补：GOAP 负责「预先规划一串动作达成目标」，
// 执行阶段可由 FSM/行为树驱动每个动作的完成。

namespace FabPlay.Core

open System

/// 世界状态：键值对集合。'key 需 comparison（用作 Map 键），'value 需 equality（前置匹配）。
type WorldState<'key, 'value when 'key: comparison and 'value: equality> = Map<'key, 'value>

/// 一个 GOAP 动作。
[<NoEquality; NoComparison>]
type GoapAction<'key, 'value when 'key: comparison and 'value: equality> = {
    Id: string
    /// 执行代价（>0，越大越不愿选）。
    Cost: float
    /// 前置条件：执行前当前状态必须包含这些键值。
    Preconditions: WorldState<'key, 'value>
    /// 效果：执行后这些键值被写入/覆盖到状态。
    Effects: WorldState<'key, 'value>
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module GoapAction =

    let create id cost : GoapAction<'key, 'value> =
        { Id = id; Cost = max 0.0 cost; Preconditions = Map.empty; Effects = Map.empty }

    let withCost cost (a: GoapAction<'key, 'value>) = { a with Cost = max 0.0 cost }

    /// 设置一个前置条件（键值必须匹配）。
    let requires key value (a: GoapAction<'key, 'value>) =
        { a with Preconditions = Map.add key value a.Preconditions }

    /// 批量设置前置条件。
    let requiresMany (ps: ('key * 'value) seq) (a: GoapAction<'key, 'value>) =
        { a with Preconditions = (a.Preconditions, ps) ||> Seq.fold (fun m (k, v) -> Map.add k v m) }

    /// 设置一个效果（键值写入）。
    let effects key value (a: GoapAction<'key, 'value>) =
        { a with Effects = Map.add key value a.Effects }

    /// 批量设置效果。
    let effectsMany (es: ('key * 'value) seq) (a: GoapAction<'key, 'value>) =
        { a with Effects = (a.Effects, es) ||> Seq.fold (fun m (k, v) -> Map.add k v m) }

/// GOAP 目标：需要最终状态满足的键值子集。
type GoapGoal<'key, 'value when 'key: comparison and 'value: equality> = {
    Name: string
    Target: WorldState<'key, 'value>
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Goap =

    /// 判断状态 s 是否满足目标 t：t 中每个键在 s 中存在且值相等。
    let satisfies (goal: WorldState<'key, 'value>) (state: WorldState<'key, 'value>) =
        goal |> Map.forall (fun k v ->
            match Map.tryFind k state with
            | Some sv -> sv = v
            | None -> false)

    /// 判断动作的前置条件是否被当前状态满足。
    let isRunnable (action: GoapAction<'key, 'value>) (state: WorldState<'key, 'value>) =
        satisfies action.Preconditions state

    /// 应用动作效果到状态（写入/覆盖）。
    let apply (action: GoapAction<'key, 'value>) (state: WorldState<'key, 'value>) =
        (state, action.Effects) ||> Map.fold (fun m k v -> Map.add k v m)

    /// 启发式：目标中尚未被当前状态满足的键数（每个缺口代价 1，可接受的下界）。
    let private heuristic (goal: WorldState<'key, 'value>) (state: WorldState<'key, 'value>) =
        goal
        |> Map.fold (fun acc k v ->
            match Map.tryFind k state with
            | Some sv when sv = v -> acc
            | _ -> acc + 1.0) 0.0

    // A* 搜索节点：(state, g, f, pathRev)
    type private Node<'key, 'value when 'key: comparison and 'value: equality> = {
        State: WorldState<'key, 'value>
        G: float
        F: float
        PathRev: string list
    }

    // 基于 ResizeArray 的最小堆（按 F 升序）。
    let private heapPush (heap: ResizeArray<Node<'key, 'value>>) (node: Node<'key, 'value>) =
        heap.Add node
        let mutable i = heap.Count - 1
        while i > 0 do
            let p = (i - 1) / 2
            if heap.[i].F < heap.[p].F then
                let tmp = heap.[i]
                heap.[i] <- heap.[p]
                heap.[p] <- tmp
                i <- p
            else i <- 0

    let private heapPop (heap: ResizeArray<Node<'key, 'value>>) =
        let top = heap.[0]
        let last = heap.Count - 1
        heap.[0] <- heap.[last]
        heap.RemoveAt last
        let mutable i = 0
        let mutable cont = true
        while cont && heap.Count > 0 do
            let left = 2 * i + 1
            let right = left + 1
            let mutable smallest = i
            if left < heap.Count && heap.[left].F < heap.[smallest].F then smallest <- left
            if right < heap.Count && heap.[right].F < heap.[smallest].F then smallest <- right
            if smallest <> i then
                let tmp = heap.[i]
                heap.[i] <- heap.[smallest]
                heap.[smallest] <- tmp
                i <- smallest
            else cont <- false
        top

    /// 规划一条动作序列以达成目标。
    /// maxExpansions 为安全阀，防止状态空间过大时长时间搜索。
    let plan (maxExpansions: int)
             (actions: GoapAction<'key, 'value> list)
             (start: WorldState<'key, 'value>)
             (goal: GoapGoal<'key, 'value>)
             : string list option =
        if satisfies goal.Target start then Some []
        else
            let openHeap = ResizeArray<Node<'key, 'value>> 32
            let closed = System.Collections.Generic.HashSet<WorldState<'key, 'value>>()
            let startNode = { State = start; G = 0.0; F = heuristic goal.Target start; PathRev = [] }
            heapPush openHeap startNode
            let mutable result: string list option = None
            let mutable expansions = 0
            let mutable found = false

            while not found && openHeap.Count > 0 && expansions < maxExpansions do
                let cur = heapPop openHeap
                if closed.Contains cur.State then ()
                else
                    closed.Add cur.State |> ignore
                    expansions <- expansions + 1
                    if satisfies goal.Target cur.State then
                        found <- true
                        result <- Some (List.rev cur.PathRev)
                    else
                        for act in actions do
                            if isRunnable act cur.State then
                                let nextState = apply act cur.State
                                if not (closed.Contains nextState) then
                                    let ng = cur.G + act.Cost
                                    let nf = ng + heuristic goal.Target nextState
                                    heapPush openHeap {
                                        State = nextState; G = ng; F = nf
                                        PathRev = act.Id :: cur.PathRev
                                    }
            result

    /// 用默认安全阀（10000 次扩展）规划。
    let planDefault (actions: GoapAction<'key, 'value> list)
                    (start: WorldState<'key, 'value>)
                    (goal: GoapGoal<'key, 'value>) =
        plan 10000 actions start goal
