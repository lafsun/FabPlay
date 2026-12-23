module FabPlay.Core.Scheduler

// ============================================================
// Scheduler — 运行时动态定时器 / 协程式延时调度器
// ============================================================
//
// 用途：游戏中无法预先编排的运行时定时事件，例如
//   * "2.5 秒后生成一波敌人"
//   * "每 0.3 秒连射，松开按键时取消"
//   * "0.5 秒后自爆，期间可被击毁取消"
//
// 与 Timeline 的区别：
//   * Timeline 是「声明式」的 —— 全部 cue/track 在创建时确定，适合脚本/动画序列；
//   * Scheduler 是「命令式动态」的 —— 运行时随时 after/every/repeat 增删，
//     适合由游戏状态即兴触发的计时。两者互补，可同时使用。
//
// 设计原则：
//   * 纯数据 + 纯函数 —— Scheduler<'msg> 是不可变值，直接放进 Elmish Model；
//     update 返回「新调度器 + 本帧到点的消息列表」，调用方把消息派发出去即可。
//   * 帧率无关 —— 时间单位为「秒」，内部用累计时间比较，不依赖帧数。
//   * 稳定标识 —— 每个定时器返回不透明的 TimerId，cancel 时使用；
//     id 单调递增，不会在同一调度器生命周期内复用。
//   * 大步长护栏 —— 单帧 delta 过大（卡顿 / 切后台回来）时，
//     周期性定时器最多补发 maxStepsPerFrame 次，避免在一帧内洪水式触发。

open System

/// 不透明的定时器标识。由 after/every/repeat 返回，用于 cancel。
type TimerId = TimerId of uint64

type ScheduleKind =
    /// 在 delay 秒后触发一次，然后移除
    | Once of delay: float
    /// 每 interval 秒触发一次，永久持续直到被取消
    | Every of interval: float
    /// 每 interval 秒触发一次，共触发 times 次后自动移除
    | Repeat of interval: float * times: int

type Timer<'msg> = {
    Id: TimerId
    Kind: ScheduleKind
    /// 下一次触发的绝对时间（相对调度器自己的累计时钟）
    NextAt: float
    /// 携带的消息载荷
    Msg: 'msg
}

/// 不可变的运行时调度器。用 Scheduler.create 构造，放进 Model 每帧推进。
type Scheduler<'msg when 'msg: comparison> = {
    Time: float
    NextId: uint64
    Timers: Map<TimerId, Timer<'msg>>
}

/// 单帧 update 的可选护栏配置。
[<RequireQualifiedAccess>]
type UpdateOptions = {
    /// 周期性定时器在单帧内的最大补发次数（防止卡顿后一帧洪水触发）。默认 8。
    MaxStepsPerFrame: int
}
    with
    static member Default = { MaxStepsPerFrame = 8 }

[<RequireQualifiedAccess>]
module Scheduler =

    /// 一个空的调度器（时钟为 0，无定时器）。
    let empty<'msg when 'msg: comparison> : Scheduler<'msg> =
        { Time = 0.0; NextId = 0UL; Timers = Map.empty }

    let private nowId (s: Scheduler<'msg>) = TimerId s.NextId

    let private addTimer (kind: ScheduleKind) (delay: float) (msg: 'msg) (s: Scheduler<'msg>) =
        let id = nowId s
        let timer = { Id = id; Kind = kind; NextAt = s.Time + delay; Msg = msg }
        let next =
            { s with
                NextId = s.NextId + 1UL
                Timers = s.Timers.Add(id, timer) }
        next, id

    /// 在 delay 秒后触发一次 msg，返回 (新调度器, 定时器 id)。
    /// delay <= 0 时会在下次 update 立即触发（仍要等一帧，符合"下一个时机"语义）。
    let after (delay: float) (msg: 'msg) (s: Scheduler<'msg>) =
        addTimer (Once delay) delay msg s

    /// 每 interval 秒触发一次 msg（永久，直到 cancel）。
    /// 首次触发在 interval 秒后。返回 (新调度器, 定时器 id)。
    let every (interval: float) (msg: 'msg) (s: Scheduler<'msg>) =
        addTimer (Every interval) interval msg s

    /// 每 interval 秒触发一次 msg，共触发 times 次后自动移除。
    /// times <= 0 等价于不添加（直接返回原调度器与一个无效 id）。
    let repeat (interval: float) (times: int) (msg: 'msg) (s: Scheduler<'msg>) =
        if times <= 0 then s, TimerId System.UInt64.MaxValue
        else addTimer (Repeat(interval, times)) interval msg s

    /// 取消指定定时器（若已触发/不存在则无操作）。
    let cancel (id: TimerId) (s: Scheduler<'msg>) =
        { s with Timers = s.Timers.Remove id }

    /// 批量取消定时器。
    let cancelMany (ids: #seq<TimerId>) (s: Scheduler<'msg>) =
        (s, ids) ||> Seq.fold (fun acc id -> { acc with Timers = acc.Timers.Remove id })

    /// 是否还有未触发的定时器。
    let hasPending (s: Scheduler<'msg>) = s.Timers.Count > 0

    /// 推进时钟 delta 秒，返回 (新调度器, 本帧到点的消息列表)。
    /// 消息列表按其应触发的时间先后排序；同一时刻多个定时器的顺序取决于 id 递增序（先添加先触发）。
    let rec update (delta: float) (s: Scheduler<'msg>) =
        updateWith UpdateOptions.Default delta s

    /// 同 update，但可指定 MaxStepsPerFrame 等护栏。
    and updateWith (options: UpdateOptions) (delta: float) (s: Scheduler<'msg>) =
        if s.Timers.Count = 0 then
            // 没有定时器时仍然推进时钟，保证 after 之后的相对时间正确
            { s with Time = s.Time + delta }, []
        else
            let target = s.Time + delta
            let maxSteps = max 1 options.MaxStepsPerFrame

            // 循环收集到点事件：因为补发可能让某个周期定时器在本帧内多次触发，
            // 用步进方式逐次处理，每次取最早到点的定时器。
            let mutable cur = s
            let fired = ResizeArray<'msg>()
            let mutable guard = 0
            let mutable continueLoop = true

            while continueLoop do
                // 找当前最早到点的定时器（NextAt <= target）
                let mutable nextHit: Timer<'msg> option = None
                for kv in cur.Timers do
                    let t = kv.Value
                    if t.NextAt <= target then
                        match nextHit with
                        | None -> nextHit <- Some t
                        | Some n when t.NextAt < n.NextAt || (t.NextAt = n.NextAt && compare t.Id n.Id < 0) ->
                            nextHit <- Some t
                        | _ -> ()

                match nextHit with
                | None -> continueLoop <- false
                | Some hit ->
                    guard <- guard + 1
                    if guard > maxSteps then
                        // 超过护栏：再触发这一个后把时钟直接对齐到 target，
                        // 丢弃中间补发，防止下一帧继续堆积造成洪水。
                        fired.Add(hit.Msg)
                        let afterHit =
                            match hit.Kind with
                            | Once _ ->
                                { cur with Timers = cur.Timers.Remove hit.Id }
                            | Every interval ->
                                { cur with Timers = cur.Timers.Add(hit.Id, { hit with NextAt = target + interval }) }
                            | Repeat(interval, times) ->
                                if times <= 1 then { cur with Timers = cur.Timers.Remove hit.Id }
                                else { cur with Timers = cur.Timers.Add(hit.Id, { hit with Kind = Repeat(interval, times - 1); NextAt = target + interval }) }
                        cur <- { afterHit with Time = target }
                        continueLoop <- false
                    else
                        fired.Add(hit.Msg)
                        // 排期下一次 / 移除
                        cur <-
                            match hit.Kind with
                            | Once _ ->
                                { cur with Timers = cur.Timers.Remove hit.Id }
                            | Every interval ->
                                { cur with Timers = cur.Timers.Add(hit.Id, { hit with NextAt = hit.NextAt + interval }) }
                            | Repeat(interval, times) ->
                                if times <= 1 then
                                    { cur with Timers = cur.Timers.Remove hit.Id }
                                else
                                    { cur with
                                        Timers = cur.Timers.Add(hit.Id, { hit with Kind = Repeat(interval, times - 1); NextAt = hit.NextAt + interval }) }

            { cur with Time = target }, fired |> Seq.toList
