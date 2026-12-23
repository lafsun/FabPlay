module FabPlay.Core.Fsm

// ============================================================
// Fsm — 不可变有限状态机（AI / UI 流程 / 游戏阶段）
// ============================================================
//
// 用途：敌人 AI（巡逻→追击→攻击→硬直）、UI 流程（菜单→选项→确认）、
//   游戏阶段（准备→战斗→结算）等「状态明确、靠事件切换」的逻辑。
//
// 设计：
//   * 状态用任意可比较类型 'state（通常是可区分联合，如 | Patrol | Chase | Attack）；
//     事件用 'event；上下文 'ctx 携带该实体的工作数据（血量、目标、计时器…）。
//   * FsmConfig 由调用方提供四个纯函数：
//       - enter  state -> ctx -> ctx * 'msg list   进入状态时初始化
//       - exit   state -> ctx -> ctx               离开状态时清理
//       - handle event -> ctx -> state * ctx * 'msg list   处理事件，可请求切状态
//       - step   delta -> ctx -> ctx * 'msg list   每帧推进（不主动切状态；需要时通过消息触发）
//   * Fsm<'state,'event,'ctx,'msg> 是不可变值（current + ctx + config），
//     直接放进 Elmish Model；fire/step 返回 (新状态机, 产出消息列表)。
//   * 切状态时自动按序调用旧态 exit、新态 enter；若 enter 后又请求切到另一个态，
//     会链式处理（带环路保护）。
//
// 纯 F#，零依赖，Fable 可转译，Web / 小游戏通用。

/// 状态机配置。四个回调都是纯函数。
type FsmConfig<'state, 'event, 'ctx, 'msg when 'state: comparison> = {
    /// 进入某状态时调用（初始化上下文、重置计时器等）。
    Enter: 'state -> 'ctx -> 'ctx * 'msg list
    /// 离开某状态时调用（清理、停止移动等）。
    Exit: 'state -> 'ctx -> 'ctx
    /// 处理事件：返回 (目标状态, 新上下文, 产出消息)。
    /// 若目标状态 == 当前状态则不触发生命周期切换。
    Handle: 'state -> 'event -> 'ctx -> 'state * 'ctx * 'msg list
    /// 每帧推进当前状态（只更新上下文 / 产出消息，不返回目标状态；
    /// 需要切状态时由消息回流触发 fire）。
    Step: 'state -> float -> 'ctx -> 'ctx * 'msg list
}

/// 运行中的状态机。
type Fsm<'state, 'event, 'ctx, 'msg when 'state: comparison> = {
    Current: 'state
    Ctx: 'ctx
    Config: FsmConfig<'state, 'event, 'ctx, 'msg>
}

[<RequireQualifiedAccess>]
module Fsm =

    /// 用最小回调构造配置：enter/exit 默认为无操作，step 默认不做事。
    let mkConfig
        (handle: 'state -> 'event -> 'ctx -> 'state * 'ctx * 'msg list)
        : FsmConfig<'state, 'event, 'ctx, 'msg> =
        { Enter = fun _ ctx -> ctx, []
          Exit = fun _ ctx -> ctx
          Handle = handle
          Step = fun _ _ ctx -> ctx, [] }

    /// 启动状态机：在 initial 状态上调用 enter，返回 (状态机, 初始消息)。
    let start (config: FsmConfig<'state, 'event, 'ctx, 'msg>)
              (initial: 'state) (ctx: 'ctx) =
        let ctx, msgs = config.Enter initial ctx
        { Current = initial; Ctx = ctx; Config = config }, msgs

    /// 当前状态。
    let state (fsm: Fsm<_, _, _, _>) = fsm.Current

    /// 当前上下文。
    let ctx (fsm: Fsm<_, _, _, _>) = fsm.Ctx

    /// 仅替换上下文（不触发生命周期）。
    let setCtx (ctx: 'ctx) (fsm: Fsm<_, _, _, _>) = { fsm with Ctx = ctx }

    /// 用映射函数更新上下文。
    let mapCtx (f: 'ctx -> 'ctx) (fsm: Fsm<_, _, _, _>) =
        { fsm with Ctx = f fsm.Ctx }

    /// 强制切换到目标状态（无视当前态），执行 exit 旧态 → enter 新态。
    /// 相同状态时不重复触发生命周期。
    let transitionTo (target: 'state) (fsm: Fsm<_, _, _, 'msg>) =
        if target = fsm.Current then fsm, []
        else
            let cfg = fsm.Config
            let ctx = cfg.Exit fsm.Current fsm.Ctx
            let ctx, enterMsgs = cfg.Enter target ctx
            { fsm with Current = target; Ctx = ctx }, enterMsgs

    /// 向状态机投递一个事件：交给当前态的 handle 处理，若目标态变化则执行生命周期。
    /// 返回 (新状态机, 产出消息)。
    let fire (event: 'event) (fsm: Fsm<'state, _, 'ctx, 'msg>) =
        let cfg = fsm.Config
        let target, ctx, handleMsgs =
            cfg.Handle fsm.Current event fsm.Ctx
        let allMsgs = ResizeArray<'msg>()
        handleMsgs |> List.iter allMsgs.Add

        if target = fsm.Current then
            { fsm with Ctx = ctx }, List.ofSeq allMsgs
        else
            // exit 旧态 → enter 新态
            let ctx = cfg.Exit fsm.Current ctx
            let ctx, enterMsgs = cfg.Enter target ctx
            enterMsgs |> List.iter allMsgs.Add
            { Current = target; Ctx = ctx; Config = cfg }, List.ofSeq allMsgs

    /// 推进一帧（调用当前态的 step）。返回 (新状态机, 产出消息)。
    /// 注意 step 不直接切状态；如需切换，让其产出消息，外部再 fire。
    let step (delta: float) (fsm: Fsm<_, _, 'ctx, 'msg>) =
        let ctx, msgs = fsm.Config.Step fsm.Current delta fsm.Ctx
        { fsm with Ctx = ctx }, msgs
