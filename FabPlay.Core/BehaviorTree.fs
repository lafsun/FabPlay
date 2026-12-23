// BehaviorTree.fs
// Core 层：轻量、不可变的行为树（Behavior Tree）。
//
// 纯 F# 零依赖，Fable 可转译，无 DOM 依赖。
//
// 设计：
//   * 节点是不可变的树描述：Behavior<'ctx,'msg>。叶子由用户函数实现：
//       ctx -> Status<'ctx,'msg>
//     叶子可在返回 Running 时给出一个「被更新的 ctx」与可选消息，
//     使行为树能在不可变模型中携带自身运行数据（计时器、目标缓存等）。
//   * Status = Success | Failure | Running of ('ctx * 'msg list)
//     Running 携带推进后的上下文，Composite/Decorator 会向下传递该上下文，
//     从而支持长任务（如「走到目标」多帧未完成）。
//   * tick 入口：BehaviorTree.tick ctx tree -> (ctx, Status, 'msg list)
//     每帧调用一次，返回新上下文与收集到的消息（叶子产出的事件）。

namespace FabPlay.Core

/// 行为节点的执行结果。
/// Running 携带「更新后的上下文」与本帧产出的消息，供长任务推进状态。
type BtStatus<'ctx, 'msg> =
    | BtSuccess
    | BtFailure
    | BtRunning of ctx: 'ctx * msgs: 'msg list

/// 行为树节点（不可变树）。'ctx 为黑板/实体上下文，'msg 为叶子可产出的事件。
[<NoEquality; NoComparison>]
type BtNode<'ctx, 'msg> =
    /// 原子行为：由用户函数执行，返回 Success/Failure/Running。
    | Leaf of ('ctx -> BtStatus<'ctx, 'msg>)
    /// 顺序执行：依次跑子节点，遇 Failure/ Running 立即返回；全部 Success 才 Success。
    /// 记忆型：从上次 Running 的子节点继续（startIndex 指定首帧起点）。
    | Sequence of children: BtNode<'ctx, 'msg> list
    /// 选择执行：依次跑子节点，遇 Success/Running 立即返回；全部 Failure 才 Failure。
    /// 记忆型：从上次 Running 的子节点继续。
    | Selector of children: BtNode<'ctx, 'msg> list
    /// 反转子节点结果（Success<->Failure），Running 透传。
    | Inverter of child: BtNode<'ctx, 'msg>
    /// 子节点 Success 时仍返回 Failure；子节点 Failure/Running 透传。
    /// 常用于「确保某动作不会让整棵树成功」或事件守卫。
    | Succeeder of child: BtNode<'ctx, 'msg>
    /// 重复执行子节点直到它返回 Failure（repeat 次）；-1 表示无限次。
    /// 每次子节点 Success 后从头再跑；子节点 Running 透传。
    | Repeater of repeat: int * child: BtNode<'ctx, 'msg>
    /// 无论子节点返回什么，都报 Success（吞掉 Failure/Running 视为本帧完成）。
    | AlwaysSuccess of child: BtNode<'ctx, 'msg>

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Bt =

    /// 构造一个叶子节点。
    let act (f: 'ctx -> BtStatus<'ctx, 'msg>) : BtNode<'ctx, 'msg> = Leaf f

    /// 叶子：纯判定，返回 Success/Failure（不修改 ctx、不产消息）。
    let condition (pred: 'ctx -> bool) : BtNode<'ctx, 'msg> =
        Leaf (fun ctx -> if pred ctx then BtSuccess else BtFailure)

    /// 叶子：始终成功（常用于占位）。
    let succeed<'ctx, 'msg> : BtNode<'ctx, 'msg> = Leaf (fun _ -> BtSuccess)
    /// 叶子：始终失败。
    let fail<'ctx, 'msg> : BtNode<'ctx, 'msg> = Leaf (fun _ -> BtFailure)

    /// 顺序节点。
    let sequence children : BtNode<'ctx, 'msg> = Sequence children
    /// 选择节点。
    let selector children : BtNode<'ctx, 'msg> = Selector children
    /// 反相器。
    let inverter child : BtNode<'ctx, 'msg> = Inverter child
    /// 成功器。
    let succeeder child : BtNode<'ctx, 'msg> = Succeeder child
    /// 重复器（repeat < 0 无限）。
    let repeater repeat child : BtNode<'ctx, 'msg> = Repeater(repeat, child)
    /// 总是成功。
    let alwaysSuccess child : BtNode<'ctx, 'msg> = AlwaysSuccess child

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module BehaviorTree =

    /// 内部 tick：返回 (最终状态, 过程中收集的消息, 最终上下文)。
    /// 本实现为「无状态复合节点」：每帧从头评估子节点；长任务应放在叶子内，
    /// 通过 BtRunning 携带的 ctx 维持自身状态。
    let rec private tickNode (ctx: 'ctx)
                             (node: BtNode<'ctx, 'msg>)
                             : BtStatus<'ctx, 'msg> * 'msg list * 'ctx =
        match node with
        | Leaf f ->
            match f ctx with
            | BtRunning (c2, msgs) -> BtRunning(c2, msgs), msgs, c2
            | BtSuccess -> BtSuccess, [], ctx
            | BtFailure -> BtFailure, [], ctx

        | Sequence children ->
            // 依次执行：全部 Success 才 Success；遇 Failure/Running 立即短路返回。
            let rec loop cur acc nodes =
                match nodes with
                | [] -> BtSuccess, List.rev acc |> List.concat, cur
                | child :: rest ->
                    match tickNode cur child with
                    | BtSuccess, msgs, c2 -> loop c2 (msgs :: acc) rest
                    | BtFailure, msgs, c2 -> BtFailure, (List.rev (msgs :: acc) |> List.concat), c2
                    | BtRunning (c2, msgs), _, c3 -> BtRunning(c3, msgs), ((List.rev acc |> List.concat) @ msgs), c3
            loop ctx [] children

        | Selector children ->
            // 依次尝试：任一 Success/Running 即返回；全部 Failure 才 Failure。
            let rec loop cur acc nodes =
                match nodes with
                | [] -> BtFailure, List.rev acc |> List.concat, cur
                | child :: rest ->
                    match tickNode cur child with
                    | BtFailure, msgs, c2 -> loop c2 (msgs :: acc) rest
                    | BtSuccess, msgs, c2 -> BtSuccess, (List.rev (msgs :: acc) |> List.concat), c2
                    | BtRunning (c2, msgs), _, c3 -> BtRunning(c3, msgs), ((List.rev acc |> List.concat) @ msgs), c3
            loop ctx [] children

        | Inverter child ->
            match tickNode ctx child with
            | BtSuccess, msgs, c -> BtFailure, msgs, c
            | BtFailure, msgs, c -> BtSuccess, msgs, c
            | BtRunning (c, msgs), _, c2 -> BtRunning(c2, msgs), msgs, c2

        | Succeeder child ->
            // 子节点返回什么都视为 Success（Failure/Success 均吞为成功）；
            // Running 透传以保留长任务状态。
            match tickNode ctx child with
            | BtRunning (c, msgs), _, c2 -> BtRunning(c2, msgs), msgs, c2
            | _, msgs, c -> BtSuccess, msgs, c

        | Repeater(repeat, child) ->
            // 每次 tick 执行子节点一次：
            //   * 子节点 Running/Failure -> 透传（Failure 终止重复）。
            //   * 子节点 Success -> 计数 +1；未达 repeat 则返回 Running（等待下一帧再执行），
            //     达到 repeat（或 repeat 配置为 1）则返回 Success。
            //   * repeat < 0 表示无限：每次 Success 后持续返回 Running，长期运行。
            match tickNode ctx child with
            | BtSuccess, msgs, c2 ->
                if repeat = 1 then BtSuccess, msgs, c2
                else BtRunning(c2, msgs), msgs, c2
            | BtFailure, msgs, c2 -> BtFailure, msgs, c2
            | BtRunning (c2, msgs), _, c3 -> BtRunning(c3, msgs), msgs, c3

        | AlwaysSuccess child ->
            // 与 Succeeder 等价：Failure/Success 均视为 Success，Running 透传。
            match tickNode ctx child with
            | BtRunning (c, msgs), _, c2 -> BtRunning(c2, msgs), msgs, c2
            | _, msgs, c -> BtSuccess, msgs, c

    /// 推进整棵行为树一帧。返回 (新上下文, 状态, 产出的消息列表)。
    let tick (ctx: 'ctx) (tree: BtNode<'ctx, 'msg>) : 'ctx * BtStatus<'ctx, 'msg> * 'msg list =
        let status, msgs, finalCtx = tickNode ctx tree
        finalCtx, status, msgs
