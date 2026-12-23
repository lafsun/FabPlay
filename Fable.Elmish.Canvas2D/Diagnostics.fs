/// 临时性能诊断埋点。默认**关闭**，关闭时所有记录函数在第一条 if 处返回，热路径开销可忽略。
///
/// 用途：区分「卡顿」（单帧耗时超 vsync）与「跳动」（位移增量不均匀）两类不同病因。
/// 前者看 opsMs / drawMs / 各类计数器，后者看 interval 抖动与位移增量分布。
///
/// 宿主控制台用法（浏览器 DevTools / 抖音开发者工具均可）。
/// 需宿主入口先调用一次 `install ()` 挂载全局对象，随后：
///   __fabdiag.enable()    开始采集
///   __fabdiag.report()    打印统计
///   __fabdiag.reset()     清空样本
///   __fabdiag.disable()   停止采集
module Fable.Elmish.Canvas2DDiagnostics

open Fable.Core
open Fable.Core.JsInterop
open System.Collections.Generic

/// 高精度时钟。小游戏宿主未必有 performance，回退到 Date.now（精度 1ms，仅影响细粒度耗时）。
[<Emit("(typeof performance !== 'undefined' && performance.now) ? performance.now() : Date.now()")>]
let now () : float = jsNative

/// 已用 JS 堆（字节）。仅 Chromium 系提供 performance.memory，其余宿主返回 0。
/// 用途：堆占用突然下降即刚发生过一次 GC —— 这是长帧最常见的原因，
/// 单看耗时无法区分 GC 与业务代码变慢，看堆的锯齿就能直接定性。
[<Emit("(typeof performance !== 'undefined' && performance.memory) ? performance.memory.usedJSHeapSize : 0")>]
let heapUsed () : float = jsNative

[<Emit("console.log($0)")>]
let private log (s: string) : unit = jsNative

[<Emit("globalThis.__fabdiag = $0")>]
let private setGlobal (o: obj) : unit = jsNative

/// 采集总开关。false 时不分配、不计时。
let mutable enabled = false

/// 引擎写入的「逻辑坐标 → 设备像素」总缩放（dpr × letterbox Scale）。
/// 游戏侧渲染代码只知道逻辑坐标，无法自行换算成屏幕上的实际像素位移，
/// 而「亚像素取整」这类抖动只在设备像素尺度上才看得见，故由引擎在此透出。
/// 0 表示尚未渲染过任何一帧。
let mutable viewScale = 0.0

let viewScaleHint () = viewScale

// ============================================================
// 环形缓冲
// ============================================================

/// 每个通道的样本容量：600 ≈ 10 秒 @60fps
let private cap = 600

/// 定长环形缓冲：避免采集期间持续分配触发 GC，反过来污染被测数据
type private Channel() =
    let buf = Array.zeroCreate<float> cap
    let mutable count = 0
    let mutable head = 0

    member _.Add(v: float) =
        buf.[head] <- v
        head <- (head + 1) % cap
        if count < cap then count <- count + 1

    member _.Count = count

    /// 最近一个样本（用于异常帧现场里回看上一帧的耗时）
    member _.Last =
        if count = 0 then None
        else Some buf.[(head - 1 + cap) % cap]

    /// 按时间顺序（最旧 → 最新）导出样本副本
    member _.Snapshot() =
        let n = count
        let out = Array.zeroCreate<float> n
        let start = (head - n + cap) % cap
        for i in 0 .. n - 1 do
            out.[i] <- buf.[(start + i) % cap]
        out

    member _.Clear() =
        count <- 0
        head <- 0

let private channels = Dictionary<string, Channel>()
let private counters = Dictionary<string, int>()
/// 保持首次出现顺序，让报告的行序稳定可读
let private channelOrder = ResizeArray<string>()
let private counterOrder = ResizeArray<string>()

/// 全程峰值：环形缓冲只保留最近 600 帧，罕发的长帧会被后续样本挤出统计，
/// 于是「案发现场」在报告里消失、只剩一个孤零零的计数器。这里独立记录不受窗口影响的极值。
let private peaks = Dictionary<string, float>()

// ============================================================
// 事件日志：记录罕发异常的完整现场
// ============================================================

/// 事件日志容量。异常帧本就稀少，40 条足够，超出丢弃以免无界增长。
let private eventCap = 40
let private events = ResizeArray<string>()

/// 记录一条带时刻的事件（罕发异常专用，不可放进每帧热路径）
let logEvent (text: string) =
    if enabled && events.Count < eventCap then
        events.Add(sprintf "  [t=%8.0fms] %s" (now ()) text)

// ============================================================
// 记录 API
// ============================================================

/// 记录一个数值样本（如帧间隔、耗时、位移增量）
let sample (name: string) (v: float) =
    if enabled then
        match channels.TryGetValue name with
        | true, ch -> ch.Add v
        | _ ->
            let ch = Channel()
            ch.Add v
            channels.[name] <- ch
            channelOrder.Add name
        // 全程峰值，不随环形缓冲滚动丢失
        match peaks.TryGetValue name with
        | true, p when p >= v -> ()
        | _ -> peaks.[name] <- v

/// 读取某通道最近一个样本（异常帧现场里回看上一帧的耗时，判断长帧是否由本引擎自身造成）
let lastOf (name: string) : float =
    match channels.TryGetValue name with
    | true, ch -> (match ch.Last with Some v -> v | None -> 0.0)
    | _ -> 0.0

/// 事件计数 +1（如限幅次数、canvas 重设次数）
let bump (name: string) =
    if enabled then
        match counters.TryGetValue name with
        | true, c -> counters.[name] <- c + 1
        | _ ->
            counters.[name] <- 1
            counterOrder.Add name

/// 计时辅助：enabled 为 false 时不调用时钟，直接执行 f
let inline timed (name: string) (f: unit -> 'a) : 'a =
    if enabled then
        let t0 = now ()
        let r = f ()
        sample name (now () - t0)
        r
    else
        f ()

// ============================================================
// 统计
// ============================================================

let private percentile (sorted: float[]) (p: float) =
    if sorted.Length = 0 then 0.0
    else
        let idx = int (p * float (sorted.Length - 1) + 0.5)
        sorted.[max 0 (min (sorted.Length - 1) idx)]

let private f2 (v: float) = sprintf "%.2f" v

/// 均值 / 标准差 / 分位数一行摘要。max 为窗口内最大值，peak 为全程最大值：
/// 两者差得远，说明异常发生在窗口之外 —— 别拿窗口统计得出「一切正常」的结论。
let private describe (name: string) (xs: float[]) =
    if xs.Length = 0 then sprintf "  %-14s (无样本)" name
    else
        let n = float xs.Length
        let mean = Array.sum xs / n
        let variance = xs |> Array.sumBy (fun x -> (x - mean) * (x - mean)) |> fun s -> s / n
        let sd = sqrt variance
        let sorted = Array.copy xs
        Array.sortInPlace sorted
        let peakStr =
            match peaks.TryGetValue name with
            | true, p -> sprintf " peak=%-7s" (f2 p)
            | _ -> ""
        sprintf "  %-14s n=%-4d mean=%-7s sd=%-7s p50=%-7s p95=%-7s p99=%-7s max=%-7s%s"
            name xs.Length (f2 mean) (f2 sd)
            (f2 (percentile sorted 0.50)) (f2 (percentile sorted 0.95))
            (f2 (percentile sorted 0.99)) (f2 (percentile sorted 1.0)) peakStr

/// 帧间隔直方图：桶边界围绕 60Hz(16.67ms) / 120Hz(8.33ms) 设置，
/// 一眼看出是稳定在某个刷新率、还是在两档之间来回跳
let private intervalBuckets = [| 8.0; 12.0; 14.0; 16.0; 17.0; 18.0; 20.0; 25.0; 34.0; 50.0 |]

let private histogram (xs: float[]) =
    let edges = intervalBuckets
    let counts = Array.zeroCreate<int> (edges.Length + 1)
    for x in xs do
        let mutable i = 0
        while i < edges.Length && x >= edges.[i] do
            i <- i + 1
        counts.[i] <- counts.[i] + 1
    let total = max 1 xs.Length
    let lines = ResizeArray<string>()
    for i in 0 .. counts.Length - 1 do
        if counts.[i] > 0 then
            let label =
                if i = 0 then sprintf "    <%.1f" edges.[0]
                elif i = counts.Length - 1 then sprintf "   >=%.1f" edges.[edges.Length - 1]
                else sprintf "%5.1f-%.1f" edges.[i - 1] edges.[i]
            let pct = 100.0 * float counts.[i] / float total
            let bar = String.replicate (max 1 (int (pct / 2.0))) "#"
            lines.Add(sprintf "    %-12s %5d (%5.1f%%) %s" label counts.[i] pct bar)
    String.concat "\n" lines

/// 相邻样本一阶差的绝对值 —— 跳动的直接量化指标：
/// 帧间隔的 |Δ| 大 = 节奏不稳；位移增量的 |Δ| 大 = 画面上肉眼可见的忽快忽慢
let private jitter (xs: float[]) =
    if xs.Length < 2 then [||]
    else Array.init (xs.Length - 1) (fun i -> abs (xs.[i + 1] - xs.[i]))

let private snapshotOf (name: string) =
    match channels.TryGetValue name with
    | true, ch -> ch.Snapshot()
    | _ -> [||]

/// 打印报告
let report () =
    let sb = ResizeArray<string>()
    sb.Add "===== fabdiag ====="
    sb.Add(sprintf "enabled=%b  单位: 时间 ms / 其余见通道名" enabled)

    if channelOrder.Count = 0 && counterOrder.Count = 0 then
        sb.Add "  (未采集到任何样本 —— 先调用 __fabdiag.enable() 再玩几秒)"
    else
        sb.Add "-- 通道 --"
        for name in channelOrder do
            sb.Add(describe name (snapshotOf name))

        // 帧节奏专项：直方图 + 一阶抖动
        let interval = snapshotOf "interval"
        if interval.Length > 0 then
            sb.Add "-- 帧间隔直方图 (ms) --"
            sb.Add(histogram interval)
            sb.Add "-- 一阶抖动 |Δ| （越小越顺） --"
            sb.Add(describe "d(interval)" (jitter interval))

        // 位移增量抖动：由游戏侧调 sample "fruitStep" 提供
        let step = snapshotOf "fruitStep"
        if step.Length > 0 then
            sb.Add(describe "d(fruitStep)" (jitter step))

        // 物理时间 vs 真实时间：限幅会"吞时间"，比值 <1 即物理落后于墙钟
        let dt = snapshotOf "deltaMs"
        if interval.Length > 0 && dt.Length > 0 then
            let ratio = Array.sum dt / Array.sum interval
            sb.Add(sprintf "-- 物理时间 / 真实时间 = %.4f （<1 表示限幅吞掉了时间）" ratio)

        if counterOrder.Count > 0 then
            sb.Add "-- 计数器 --"
            let frames =
                match counters.TryGetValue "frames" with
                | true, c when c > 0 -> float c
                | _ -> 0.0
            for name in counterOrder do
                let c = counters.[name]
                if frames > 0.0 then
                    sb.Add(sprintf "  %-20s %6d  (%.1f%% of frames)" name c (100.0 * float c / frames))
                else
                    sb.Add(sprintf "  %-20s %6d" name c)

        if events.Count > 0 then
            sb.Add(sprintf "-- 异常帧现场 (%d 条%s) --" events.Count (if events.Count >= eventCap then "，已达上限" else ""))
            for e in events do
                sb.Add e

    sb.Add "==================="
    log (String.concat "\n" sb)

let reset () =
    for kv in channels do
        kv.Value.Clear()
    channels.Clear()
    channelOrder.Clear()
    counters.Clear()
    counterOrder.Clear()
    peaks.Clear()
    events.Clear()

let enable () =
    reset ()
    enabled <- true
    log "[fabdiag] 采集已开启，玩几秒后调用 __fabdiag.report()"

let disable () =
    enabled <- false
    log "[fabdiag] 采集已关闭"

// 暴露到宿主全局，便于在控制台随时开关（不触碰 DOM，小游戏环境同样可用）。
//
// 本模块属于通用库，故**不在加载时自动挂载** —— 擅自占用 globalThis.__fabdiag
// 会与下游宿主的命名冲突，且下游无法关闭。改由宿主入口显式调用一次。
let install () =
    setGlobal (
        createObj [
            "enable" ==> enable
            "disable" ==> disable
            "report" ==> report
            "reset" ==> reset
        ]
    )
    log "[fabdiag] 已挂载 globalThis.__fabdiag，调用 __fabdiag.enable() 开始采集"
