module FabPlay.Core.Coroutine

// ============================================================
// Coroutine — 不可变协程 / 脚本序列
// ============================================================
//
// 用途：以「命令式脚本」的方式编排时序逻辑——刷怪波次、过场演出、延迟触发、
//   一连串等待与消息派发——而无需在 Model 里手写大量状态机标志位。
//
// 与 Scheduler 的分工：
//   * Scheduler 适合「单点定时」：after/every/repeat，彼此独立、无上下文。
//   * Coroutine 适合「有顺序、有分支、可等待条件」的脚本：
//       wait 1.0 -> emit SpawnWave -> waitUntil bossDead -> emit Win
//
// 模型：
//   * 一个协程是函数： Coroutine<'msg> = 已等待时间 -> StepResult<'msg>
//       - Pending(waitRemain, next)   还需等待 waitRemain 秒，之后继续执行 next
//       - Yield(msgs, next)           立即派发 msgs，下一帧继续 next
//       - WaitUntil(cond, next)       每帧检查 cond ()，为真时继续 next
//       - Completed                   协程结束
//   * CoroutineSystem<'msg when 'msg: comparison> 维护活跃协程集合，每帧 step 推进。
//   * 完全不可变，直接放进 Elmish Model；step 返回 (新系统, 本帧产出的消息列表)。
//
// 纯 F# 子集，零依赖，Fable 可转译，Web / 小游戏通用。

/// 协程步进一次的结果。
type StepResult<'msg> =
    /// 还需等待剩余秒数；到时后由 next 继续。
    | Pending of waitRemain: float * next: Coroutine<'msg>
    /// 立即派发若干消息；next 在下一帧继续（可为 Completed 表示结束）。
    | Yield of msgs: 'msg list * next: Coroutine<'msg>
    /// 每帧轮询条件；条件成立时由 next 继续。
    | WaitUntil of condition: (unit -> bool) * next: Coroutine<'msg>
    /// 协程执行完毕。
    | Completed

/// 一个协程：接收「自上次步进以来累计的可用时间（秒）」，返回步进结果。
and Coroutine<'msg> = Coroutine of (float -> StepResult<'msg>)

/// 协程系统：管理若干同时运行的协程。
/// 'msg 要求 comparison 仅为便于内部去重 / 比较；协程本身不依赖此约束。
type CoroutineSystem<'msg when 'msg: comparison> = {
    NextId: uint64
    Running: Map<uint64, Coroutine<'msg>>
}

[<RequireQualifiedAccess>]
module Coroutine =

    /// 已结束的协程。
    let completed<'msg> : Coroutine<'msg> =
        Coroutine (fun _ -> Completed)

    /// 立即派发一个消息（无后续）。
    let emit (msg: 'msg) : Coroutine<'msg> =
        Coroutine (fun _ -> Yield ([ msg ], completed))

    /// 立即派发多个消息（无后续）。
    let emitMany (msgs: 'msg list) : Coroutine<'msg> =
        Coroutine (fun _ -> Yield (msgs, completed))

    /// 等待指定秒数后结束（不产出消息）。
    let rec wait (seconds: float) : Coroutine<'msg> =
        let s = max 0.0 seconds
        Coroutine (fun dt ->
            let remain = s - dt
            if remain > 0.0 then Pending (remain, wait remain)
            else Completed)

    /// 等待到条件成立（每帧轮询）。condition 在某帧返回 true 时结束。
    let waitUntil (condition: unit -> bool) : Coroutine<'msg> =
        Coroutine (fun _ ->
            if condition () then Completed
            else WaitUntil (condition, completed))

    /// 顺序执行两个协程：先 first，完成后接 second。
    let rec sequence (first: Coroutine<'msg>) (second: Coroutine<'msg>) : Coroutine<'msg> =
        let (Coroutine step) = first
        Coroutine (fun dt ->
            match step dt with
            | Pending (remain, next) -> Pending (remain, sequence next second)
            | Yield (msgs, next) -> Yield (msgs, sequence next second)
            | WaitUntil (cond, next) -> WaitUntil (cond, sequence next second)
            | Completed ->
                // first 完成，把本帧剩余时间 dt 交给 second 起步
                let (Coroutine cstep) = second
                cstep dt)

    /// 顺序执行协程列表。
    let seqList (routines: Coroutine<'msg> list) : Coroutine<'msg> =
        List.foldBack sequence routines completed

    /// 延迟 seconds 后派发一个消息。
    let delay (seconds: float) (msg: 'msg) : Coroutine<'msg> =
        sequence (wait seconds) (emit msg)

    /// 重复执行 n 次（n<=0 时什么也不做）。每次循环之间间隔 interval 秒。
    let repeat (times: int) (interval: float) (make: int -> Coroutine<'msg>) : Coroutine<'msg> =
        if times <= 0 then completed
        else
            let rec loop i =
                if i >= times then completed
                else sequence (make i) (sequence (wait interval) (loop (i + 1)))
            loop 0

    /// 无限循环协程（每次间隔 interval 秒）。注意：永不结束，需靠 system.kill 回收。
    let loop (interval: float) (make: unit -> Coroutine<'msg>) : Coroutine<'msg> =
        let rec self () =
            sequence (make ()) (sequence (wait interval) (self ()))
        self ()

[<RequireQualifiedAccess>]
module CoroutineSystem =

    /// 空协程系统。
    let empty<'msg when 'msg: comparison> : CoroutineSystem<'msg> =
        { NextId = 0UL; Running = Map.empty }

    /// 当前活跃协程数量。
    let count (sys: CoroutineSystem<'msg>) = sys.Running.Count

    /// 启动一个协程，返回 (新系统, 协程 id)。
    /// 协程在首次 step 时若已完成会被自动清理。
    let start (routine: Coroutine<'msg>) (sys: CoroutineSystem<'msg>) =
        let id = sys.NextId
        { NextId = id + 1UL; Running = Map.add id routine sys.Running }, id

    /// 启动多个协程，返回 (新系统, id 列表)。
    let startMany (routines: Coroutine<'msg> seq) (sys: CoroutineSystem<'msg>) =
        ((sys, []), routines)
        ||> Seq.fold (fun (s, ids) r ->
            let s2, id = start r s
            s2, id :: ids)

    /// 终止指定 id 的协程（不存在则无操作）。
    let kill (id: uint64) (sys: CoroutineSystem<'msg>) =
        { sys with Running = Map.remove id sys.Running }

    /// 终止所有协程。
    let clear (sys: CoroutineSystem<'msg>) =
        { sys with Running = Map.empty }

    /// 推进所有协程一帧。dt 为本帧秒数。
    /// 返回 (新系统, 本帧所有协程产出的消息列表)。
    /// 已完成 / 等待中的协程被自动清理或保留；WaitUntil 每帧轮询。
    let step (dt: float) (sys: CoroutineSystem<'msg>) =
        let messages = ResizeArray<'msg>()
        let nextId = sys.NextId
        let mutable running = sys.Running

        // 遍历当前快照；本设计里「并行」由调用方在消息处理时
        // 调用 CoroutineSystem.start 启动新协程完成，协程本身只产出消息。
        for kvp in sys.Running do
            let id = kvp.Key
            let (Coroutine run) = kvp.Value
            let mutable routine = kvp.Value
            let mutable elapsed = dt
            let mutable alive = true
            let mutable proceed = true

            while proceed && alive do
                let (Coroutine r) = routine
                match r elapsed with
                | Completed ->
                    running <- Map.remove id running
                    alive <- false
                    proceed <- false
                | Pending (_, next) ->
                    // 时间耗尽，保留状态等待下一帧
                    running <- Map.add id next running
                    alive <- false
                    proceed <- false
                | Yield (msgs, next) ->
                    for m in msgs do messages.Add m
                    routine <- next
                    // 让后续阶段在同一帧继续推进（elapsed 归 0：
                    // 已派发消息后，后续 wait(0) 可立即完成）
                    elapsed <- 0.0
                    proceed <- true
                | WaitUntil (cond, next) ->
                    if cond () then
                        // 条件成立，本帧继续推进 next
                        routine <- next
                        proceed <- true
                    else
                        // 仍在等待：保留当前协程状态
                        running <- Map.add id routine running
                        alive <- false
                        proceed <- false

        { NextId = nextId; Running = running }, List.ofSeq messages
