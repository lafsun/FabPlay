module FabPlay.Core.Timeline

open System

// ============================================================
// Timeline — 声明式时间线 / 序列编排器
// ============================================================
//
// 用途：编排串行动画、剧情对白、镜头脚本、解谜触发序列。
// 设计原则：
//   * 纯数据 + 纯函数 — Timeline 是不可变描述，State 是可推进的运行态，
//     不碰 DOM / Elmish，由 Fable 编译为 JavaScript 供 Web 游戏共享。
//   * 帧率无关 — 所有时间单位为「秒」，用累计时间推进；
//     时间点事件按游标（cursor）触发，不漏不重。
//   * 两类构件：
//       - Cue  ：在某个绝对时间点触发一次（发消息 / 切场景 / 播音效）。
//       - Track：在 [start, start+duration) 区间持续生效，渲染时按其局部进度 0..1 插值。
//
// 与 Elmish 的接法：把 Timeline<'cue,'tag> 与 State 放进 Model，
// 每帧用 Timeline.update 推进；把返回的 fired cue 映射成业务 Msg 派发；
// 渲染层用 Timeline.trackProgress / activeTracks 取每个 Track 的缓动进度做动画。

/// 时间点事件：在 t 秒触发一次，携带载荷 'cue（通常是 Msg 或标签）。
type Cue<'cue> = {
    t: float
    cue: 'cue
}

/// 区间轨道：在 [start, start+duration) 内生效。
/// tag 用于渲染层识别（如 "dialog" / "camera-zoom" / "fade"）。
/// easing 作用于局部进度：0..1 → 0..1（用 Easing 模块的函数或自定义）。
type Track<'tag> = {
    start: float
    duration: float
    tag: 'tag
    easing: float -> float
}

/// 时间线描述（不可变）。
/// duration <= 0 表示无限时长（仅用于纯 cue 流；track 仍可正常查询）。
/// loop=true 时，越过 duration 会回到 0 并重新触发 cue（轨道也循环）。
type Timeline<'cue, 'tag> = {
    cues: Cue<'cue> array
    tracks: Track<'tag> array
    duration: float
    loop: bool
}

/// 时间线运行态。
type State = {
    /// 当前时间（秒）
    time: float
    /// 播放速率（1 = 正常；0.5 半速；2 倍速；负=倒放）
    rate: float
    /// 是否正在推进
    playing: bool
    /// 下一个待触发的 cue 在排序后数组中的下标（游标）
    cueIdx: int
}

// ============================================================
// Easing — 常用缓动函数（t:0..1 -> 0..1）
// ============================================================

/// 常用缓动函数（t:0..1 -> 0..1）。
module Easing =
    let linear (t: float) = t
    let easeInQuad t = t * t
    let easeOutQuad t = t * (2.0 - t)
    let easeInOutQuad t =
        if t < 0.5 then 2.0 * t * t
        else -1.0 + (4.0 - 2.0 * t) * t
    let easeInCubic t = t * t * t
    let easeOutCubic t = 1.0 - (1.0 - t) ** 3.0
    let easeInOutCubic t =
        if t < 0.5 then 4.0 * t * t * t
        else 1.0 - (-2.0 * t + 2.0) ** 3.0 / 2.0
    let easeInQuart t = t * t * t * t
    let easeOutQuart t = 1.0 - (1.0 - t) ** 4.0
    let easeInOutQuart t =
        if t < 0.5 then 8.0 * t * t * t * t
        else 1.0 - (-2.0 * t + 2.0) ** 4.0 / 2.0
    let easeInQuint t = t ** 5.0
    let easeOutQuint t = 1.0 - (1.0 - t) ** 5.0
    let easeInOutQuint t =
        if t < 0.5 then 16.0 * t ** 5.0
        else 1.0 - (-2.0 * t + 2.0) ** 5.0 / 2.0
    let easeInSine t = 1.0 - cos (t * Math.PI / 2.0)
    let easeOutSine t = sin (t * Math.PI / 2.0)
    let easeInOutSine t = -(cos (Math.PI * t) - 1.0) / 2.0
    let easeInExpo t =
        if t <= 0.0 then 0.0 else 2.0 ** (10.0 * t - 10.0)
    let easeOutExpo t =
        if t >= 1.0 then 1.0 else 1.0 - 2.0 ** (-10.0 * t)
    let easeInOutExpo t =
        if t <= 0.0 then 0.0
        elif t >= 1.0 then 1.0
        elif t < 0.5 then 2.0 ** (20.0 * t - 10.0) / 2.0
        else (2.0 - 2.0 ** (-20.0 * t + 10.0)) / 2.0
    let easeInCirc t = 1.0 - sqrt (1.0 - t * t)
    let easeOutCirc t = sqrt (1.0 - (t - 1.0) ** 2.0)
    let easeInOutCirc t =
        if t < 0.5 then (1.0 - sqrt (1.0 - (2.0 * t) ** 2.0)) / 2.0
        else (sqrt (1.0 - (-2.0 * t + 2.0) ** 2.0) + 1.0) / 2.0
    /// 轻微回弹（overshoot）
    let easeOutBack t =
        let c1 = 1.70158
        let c3 = c1 + 1.0
        1.0 + c3 * (t - 1.0) ** 3.0 + c1 * (t - 1.0) ** 2.0
    let easeInBack t =
        let c1 = 1.70158
        let c3 = c1 + 1.0
        c3 * t * t * t - c1 * t * t
    let easeInOutBack t =
        let c1 = 1.70158
        let c2 = c1 * 1.525
        if t < 0.5 then
            ((2.0 * t) ** 2.0 * ((c2 + 1.0) * 2.0 * t - c2)) / 2.0
        else
            ((2.0 * t - 2.0) ** 2.0 * ((c2 + 1.0) * (t * 2.0 - 2.0) + c2) + 2.0) / 2.0
    let easeOutElastic t =
        if t <= 0.0 then 0.0
        elif t >= 1.0 then 1.0
        else
            let c4 = 2.0 * Math.PI / 3.0
            2.0 ** (-10.0 * t) * sin ((t * 10.0 - 0.75) * c4) + 1.0
    let easeInElastic t =
        if t <= 0.0 then 0.0
        elif t >= 1.0 then 1.0
        else
            let c4 = 2.0 * Math.PI / 3.0
            -(2.0 ** (10.0 * t - 10.0)) * sin ((t * 10.0 - 10.75) * c4)
    let easeInOutElastic t =
        if t <= 0.0 then 0.0
        elif t >= 1.0 then 1.0
        else
            let c5 = 2.0 * Math.PI / 4.5
            if t < 0.5 then
                -(2.0 ** (20.0 * t - 10.0) * sin ((20.0 * t - 11.125) * c5)) / 2.0
            else
                2.0 ** (-20.0 * t + 10.0) * sin ((20.0 * t - 11.125) * c5) / 2.0 + 1.0
    let easeOutBounce t =
        let n1 = 7.5625
        let d1 = 2.75
        if t < 1.0 / d1 then n1 * t * t
        elif t < 2.0 / d1 then
            let t = t - 1.5 / d1
            n1 * t * t + 0.75
        elif t < 2.5 / d1 then
            let t = t - 2.25 / d1
            n1 * t * t + 0.9375
        else
            let t = t - 2.625 / d1
            n1 * t * t + 0.984375
    let easeInBounce t = 1.0 - easeOutBounce (1.0 - t)
    let easeInOutBounce t =
        if t < 0.5 then (1.0 - easeOutBounce (1.0 - 2.0 * t)) / 2.0
        else (1.0 + easeOutBounce (2.0 * t - 1.0)) / 2.0
    /// 两端平滑（smoothstep）
    let smoothstep t =
        let x = max 0.0 (min 1.0 t)
        x * x * (3.0 - 2.0 * x)

// ============================================================
// 构造
// ============================================================

let private mk duration loop cues tracks =
    { cues = cues; tracks = tracks; duration = max 0.0 duration; loop = loop }

/// 从 cue 序列与 track 序列构造时间线。cues 会按 t 升序排序。
let create (duration: float) (loop: bool)
           (cues: Cue<'cue> seq) (tracks: Track<'tag> seq) =
    let sorted = cues |> Seq.toArray |> Array.sortBy (fun c -> c.t)
    mk duration loop sorted (Seq.toArray tracks)

/// 只有 cue 的时间线（无限时长）。
let ofCues (cues: Cue<'cue> seq) =
    let sorted = cues |> Seq.toArray |> Array.sortBy (fun c -> c.t)
    mk 0.0 false sorted [||]

/// 时间点事件构造器
let cue t payload = { t = t; cue = payload }

/// 区间轨道构造器（默认线性缓动）
let track start duration tag =
    { start = start; duration = max 0.0 duration; tag = tag; easing = Easing.linear }

/// 为轨道指定缓动（管道式）
let withEasing (easing: float -> float) (t: Track<'tag>) =
    { t with easing = easing }

// ============================================================
// State
// ============================================================

/// 初始运行态（从头开始，正常速率，播放中）。
let init () =
    { time = 0.0; rate = 1.0; playing = true; cueIdx = 0 }

/// 从指定时间开始（seek）。该时间点之前的 cue 标记为已触发，不补发；
/// 之后的 cue 仍会在推进中触发。
let fromTime (t: float) (tl: Timeline<'cue, 'tag>) =
    let target =
        if tl.duration > 0.0 && tl.loop then
            let d = tl.duration
            ((t % d) + d) % d
        else max 0.0 t
    let mutable i = 0
    while i < tl.cues.Length && tl.cues.[i].t <= target do
        i <- i + 1
    { time = target; rate = 1.0; playing = true; cueIdx = i }

let play s = { s with playing = true }
let pause s = { s with playing = false }
let setRate rate s = { s with rate = rate }

/// 跳转到指定时间（语义同 fromTime）。
let seek (t: float) (tl: Timeline<'cue, 'tag>) s =
    let target =
        if tl.duration > 0.0 && tl.loop then
            let d = tl.duration
            ((t % d) + d) % d
        else max 0.0 t
    let mutable i = 0
    while i < tl.cues.Length && tl.cues.[i].t <= target do
        i <- i + 1
    { s with time = target; cueIdx = i }

/// 重置到开头
let restart () = init ()

// ============================================================
// 推进
// ============================================================

/// 极端速率 / 极小 duration 下单帧最多补发的循环圈数护栏。
let private maxWraps = 16

/// 收集 [|cues.[fromIdx] .. |] 中所有 t <= limit 的 cue，返回 (载荷列表, 新下标)。
let private drain (cues: Cue<'cue> array) fromIdx limit =
    let res = ResizeArray<'cue>()
    let mutable i = fromIdx
    while i < cues.Length && cues.[i].t <= limit do
        res.Add cues.[i].cue
        i <- i + 1
    List.ofSeq res, i

/// 推进时间线 delta 秒，返回 (新状态, 本帧触发的 cue 列表, 是否在本帧到达终点)。
/// finished 仅在非循环时间线越过 duration 时为 true（之后 playing 置 false）。
let update (delta: float) (tl: Timeline<'cue, 'tag>) (s: State) : State * 'cue list * bool =
    if not s.playing then s, [], false
    else
        let raw = s.time + delta * s.rate

        if tl.duration <= 0.0 then
            // 无限时间线：只推进游标发 cue，不循环不结束
            let fired, idx = drain tl.cues s.cueIdx raw
            { s with time = raw; cueIdx = idx }, fired, false

        elif tl.loop then
            let d = tl.duration
            if raw < 0.0 then
                // 倒放越过起点：回绕到末尾余数，不补发 cue
                let finalTime = ((raw % d) + d) % d
                let _, idx = drain tl.cues 0 finalTime
                { s with time = finalTime; cueIdx = idx }, [], false
            elif raw < d then
                // 同一圈内正常推进
                let fired, idx = drain tl.cues s.cueIdx raw
                { s with time = raw; cueIdx = idx }, fired, false
            else
                // 越过一圈或多圈
                let wraps = int (floor (raw / d))
                let wraps = min wraps maxWraps
                let finalTime = raw - float wraps * d
                let acc = ResizeArray<'cue>()
                // 1) 当前圈剩余部分：游标之后所有 t <= d 的 cue
                let tail, _ = drain tl.cues s.cueIdx d
                List.iter acc.Add tail
                // 2) 中间完整圈：每圈触发全部 cue
                for _ in 1 .. max 0 (wraps - 1) do
                    for c in tl.cues do acc.Add c.cue
                // 3) 最后一圈头部：t <= finalTime 的 cue（含 t=0）
                let head, idx = drain tl.cues 0 finalTime
                List.iter acc.Add head
                { s with time = finalTime; cueIdx = idx; playing = true },
                List.ofSeq acc, false

        else
            // 非循环有限时间线：夹到 duration
            let finished = raw >= tl.duration
            let target = if finished then tl.duration else raw
            let fired, idx = drain tl.cues s.cueIdx target
            { s with time = target; cueIdx = idx; playing = not finished },
            fired, finished

// ============================================================
// 查询（渲染用）
// ============================================================

/// 某轨道当前是否处于活跃区间 [start, end)。
let isTrackActive (time: float) (tr: Track<'tag>) =
    time >= tr.start && time < tr.start + tr.duration

/// 取轨道在当前时间的局部进度 0..1（已应用缓动）。
/// 不在活跃区间返回 None；恰好在结束点返回 1.0。
let trackProgress (time: float) (tr: Track<'tag>) : float option =
    if tr.duration <= 0.0 then None
    elif time < tr.start then None
    elif time >= tr.start + tr.duration then Some 1.0
    else
        let local = (time - tr.start) / tr.duration
        Some (tr.easing (max 0.0 (min 1.0 local)))

/// 当前所有活跃轨道及其（已缓动的）进度，按定义顺序返回。
let activeTracks (time: float) (tl: Timeline<'cue, 'tag>) : ('tag * float) list =
    let res = ResizeArray<'tag * float>()
    for tr in tl.tracks do
        match trackProgress time tr with
        | Some p -> res.Add(tr.tag, p)
        | None -> ()
    List.ofSeq res

/// 时间线总进度 0..1（无限时间线恒为 0）
let overallProgress (tl: Timeline<'cue, 'tag>) (s: State) =
    if tl.duration <= 0.0 then 0.0
    else max 0.0 (min 1.0 (s.time / tl.duration))
