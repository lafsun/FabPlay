module FabPlay.Core.Tween

open FabPlay.Core.Math

// ============================================================
// Tween — 类型化、不可变的单值补间引擎
// ============================================================
//
// 用途：驱动单个值在一段时间内从 from 插值到 to（位置、透明度、缩放、颜色分量…）。
// 设计原则：
//   * 纯数据 + 纯函数 — Tween<'T> 是不可变描述，State 是可推进的运行态，
//     不碰 DOM / Elmish，由 Fable 编译为 JavaScript 供 Web 游戏共享。
//   * 帧率无关 — 所有时间单位为「秒」，用累计时间推进。
//   * 类型化 — 通过传入 lerp : 'T -> 'T -> float -> 'T，同一引擎支持
//     float、Vec2 乃至任意自定义类型（如 RGBA 分量）。
//   * 与 Timeline 互补 — Timeline 编排串行的 cue / track 序列，
//     Tween 专注单个值的插值过程；缓动函数复用 Timeline.Easing。
//
// 与 Elmish 的接法：把 Tween<'T> 与 Tween.State 放进 Model，
// 每帧调用 Tween.update delta tween state，用返回的当前值更新模型；
// 第三个返回值 finished=true 时可派发「补间完成」消息（切场景、回收对象等）。

/// 补间描述（不可变）。
/// loops = 1 播放一次；N 播放 N 次；< 0（如 -1）表示无限循环。
/// pingpong = true 时，相邻两次循环在 from→to 与 to→from 之间往返。
type Tween<'T> = {
    from: 'T
    to': 'T
    lerp: 'T -> 'T -> float -> 'T
    duration: float
    delay: float
    easing: float -> float
    loops: int
    pingpong: bool
}

/// 补间运行态。
type State = {
    /// 含 delay 的累计耗时（秒）。
    elapsed: float
}

// ============================================================
// 构造
// ============================================================

/// 以显式插值函数构造补间（默认线性、无延迟、播放一次、不往返）。
let create (lerp: 'T -> 'T -> float -> 'T) (fromValue: 'T) (toValue: 'T) (duration: float) =
    { from = fromValue
      to' = toValue
      lerp = lerp
      duration = max 0.0 duration
      delay = 0.0
      easing = Timeline.Easing.linear
      loops = 1
      pingpong = false }

/// float 标量补间。
let scalar (fromValue: float) (toValue: float) (duration: float) =
    create lerp fromValue toValue duration

/// Vec2 向量补间。
let vec2 (fromValue: Vec2) (toValue: Vec2) (duration: float) =
    create Vec2.lerp fromValue toValue duration

/// 设置启动延迟（秒，管道式）。
let withDelay (delay: float) (t: Tween<'T>) =
    { t with delay = max 0.0 delay }

/// 设置缓动函数（管道式，可用 Timeline.Easing 模块或自定义 float->float）。
let withEasing (easing: float -> float) (t: Tween<'T>) =
    { t with easing = easing }

/// 设置循环次数（1=一次；<0 无限循环；管道式）。
let withLoops (loops: int) (t: Tween<'T>) =
    { t with loops = loops }

/// 无限循环（管道式）。
let loopForever (t: Tween<'T>) =
    { t with loops = -1 }

/// 开启往返：相邻循环方向交替（管道式）。
let withPingpong (pingpong: bool) (t: Tween<'T>) =
    { t with pingpong = pingpong }

// ============================================================
// State
// ============================================================

/// 初始运行态（从头开始）。
let init () = { elapsed = 0.0 }

/// 重置到开头。
let restart () = init ()

// ============================================================
// 推进
// ============================================================

/// 计算给定原始进度 raw（0..1，可能因越界略超出）在当前循环下的方向与端点。
/// 返回 (起始值, 结束值, 归一化进度 0..1)。
let private endpointsAt (t: Tween<'T>) (loopIndex: int) (raw: float) =
    let forward =
        if t.pingpong then loopIndex % 2 = 0
        else true
    let p = clamp01 raw
    if forward then t.from, t.to', p
    else t.to', t.from, p

/// 推进补间 delta 秒，返回 (当前插值输出, 新状态, 本帧是否刚结束)。
/// 结束后再次调用会恒速返回终点值、finished=false（不会重复触发完成）。
let update (delta: float) (t: Tween<'T>) (s: State) : 'T * State * bool =
    let elapsed = s.elapsed + delta
    let state = { elapsed = elapsed }

    // 延迟阶段：保持起点。
    if elapsed < t.delay then
        t.from, state, false

    elif t.duration <= 0.0 then
        // 零时长：立即落到终点。
        t.to', state, elapsed >= t.delay

    else
        let active = elapsed - t.delay
        let loopIndex = int (floor (active / t.duration))
        let infinite = t.loops < 0

        if infinite || loopIndex < t.loops then
            let local = active - float loopIndex * t.duration
            let raw = local / t.duration
            let a, b, p = endpointsAt t loopIndex raw
            t.lerp a b (t.easing p), state, false
        else
            // 已耗尽所有循环：停在最后一次循环的终点。
            let last = t.loops - 1
            let _, b, _ = endpointsAt t last 1.0
            // 仅在「本帧首次越过总时长」时回报 finished。
            let totalDuration = t.delay + t.duration * float t.loops
            let justFinished = s.elapsed < totalDuration && elapsed >= totalDuration
            b, state, justFinished
