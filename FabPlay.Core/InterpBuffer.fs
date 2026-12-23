// InterpBuffer.fs
// Core 层：带时间戳的状态插值缓冲（快照插值 / 延迟补偿）。
//
// 纯 F# 零依赖，Fable 可转译。
//
// 用途：网络同步中，远端实体的状态以快照 (time, value) 形式到达；为避免抖动，
// 不直接渲染最新值，而是渲染「当前渲染时间」对应的插值结果。渲染时间 =
// 最新快照时间 - Delay（延迟），这样缓冲区内始终有前后两个快照可供线性插值。
//
// 本模块对 'T 泛型：调用方提供 lerp 函数，可用于位置 Vec2、旋转 float、
// 复合状态记录等。

namespace FabPlay.Core

open FabPlay.Core.Math

/// 时间戳快照。
[<Struct>]
type Snapshot<'T> = {
    Time: float
    Value: 'T
}

/// 插值缓冲配置。
type InterpBufferConfig = {
    /// 渲染延迟（秒）。越大越平滑但越滞后；典型值 0.08~0.15。
    Delay: float
    /// 缓冲区最多保留的快照数（超出时丢弃最旧的，防止无界增长）。
    Capacity: int
    /// 当插值时间晚于所有快照时，是否允许基于最后两帧做线性外推；
    /// false 则夹取最新快照值（更稳但会有停顿）。
    Extrapolate: bool
    /// 外推最大时长（秒）；超过则停止外推并夹取最新值，防止发散。
    MaxExtrapolation: float
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module InterpBufferConfig =

    /// 默认配置：延迟 0.1s，容量 32，允许外推 0.25s。
    let defaults : InterpBufferConfig =
        { Delay = 0.1; Capacity = 32; Extrapolate = true; MaxExtrapolation = 0.25 }

    let withDelay delay (c: InterpBufferConfig) = { c with Delay = delay }
    let withCapacity cap (c: InterpBufferConfig) = { c with Capacity = max 2 cap }
    let withExtrapolation enabled (c: InterpBufferConfig) = { c with Extrapolate = enabled }

/// 不可变插值缓冲。
type InterpBuffer<'T> = {
    Config: InterpBufferConfig
    /// 按时间升序保存的快照。
    Snapshots: Snapshot<'T> list
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module InterpBuffer =

    /// 创建一个空缓冲。
    let empty (config: InterpBufferConfig) : InterpBuffer<'T> =
        { Config = config; Snapshots = [] }

    /// 使用默认配置创建空缓冲。
    let withDefaults () : InterpBuffer<'T> = empty InterpBufferConfig.defaults

    /// 当前快照数量。
    let count (b: InterpBuffer<'T>) = b.Snapshots.Length

    /// 最新快照（若有）。
    let latest (b: InterpBuffer<'T>) : Snapshot<'T> option =
        List.tryLast b.Snapshots

    /// 最旧快照（若有）。
    let oldest (b: InterpBuffer<'T>) : Snapshot<'T> option =
        List.tryHead b.Snapshots

    /// 插入一个快照：按时间升序合并；相同时间戳后到的覆盖前者；
    /// 超过容量时丢弃最旧快照。
    let push (time: float) (value: 'T) (b: InterpBuffer<'T>) : InterpBuffer<'T> =
        let snap = { Time = time; Value = value }
        // 过滤同时间戳旧值，再插入到正确位置
        let withoutSame =
            b.Snapshots |> List.filter (fun s -> s.Time <> time)
        let rec insert acc rest =
            match rest with
            | [] -> List.rev (snap :: acc)
            | h :: t when h.Time > time -> List.rev (snap :: acc) @ rest
            | h :: t -> insert (h :: acc) t
        let merged = insert [] withoutSame
        let cap = max 2 b.Config.Capacity
        let trimmed =
            if merged.Length > cap then List.skip (merged.Length - cap) merged
            else merged
        { b with Snapshots = trimmed }

    /// 清空缓冲。
    let clear (b: InterpBuffer<'T>) = { b with Snapshots = [] }

    /// 移除所有早于给定时间的快照，但保留至少一个（最新）快照供夹取。
    let prune (beforeTime: float) (b: InterpBuffer<'T>) : InterpBuffer<'T> =
        match b.Snapshots with
        | [] | [ _ ] -> b
        | snaps ->
            // 保留时间 >= beforeTime 的，以及其中最旧的一个（保证至少有一个锚点）
            let kept = snaps |> List.filter (fun s -> s.Time >= beforeTime)
            let result =
                if kept.IsEmpty then [ snaps |> List.last ]
                else kept
            { b with Snapshots = result }

    /// 在 renderTime 处采样。需要调用方提供线性插值函数 lerp。
    /// 返回 (插值后的值, 是否正在外推)。缓冲不足时返回 None。
    let sample (lerp: 'T -> 'T -> float -> 'T)
               (renderTime: float)
               (b: InterpBuffer<'T>)
               : ('T * bool) option =
        match b.Snapshots with
        | [] -> None
        | [ only ] -> Some (only.Value, false)
        | first :: _ ->
            if renderTime <= first.Time then
                Some (first.Value, false)
            else
                // 找到最后一个满足 s.Time <= renderTime 的快照作为 a，其后一个为 b。
                let rec findPair before rest =
                    match rest with
                    | [] -> before, None
                    | h :: t when h.Time <= renderTime -> findPair (Some h) t
                    | h :: _ -> before, Some h
                let a, bOpt = findPair None b.Snapshots
                match a, bOpt with
                | Some sa, Some sb ->
                    let span = sb.Time - sa.Time
                    let t = if span <= epsilon then 1.0 else (renderTime - sa.Time) / span
                    Some (lerp sa.Value sb.Value (clamp01 t), false)
                | Some sa, None ->
                    // 晚于最新快照：外推或夹取
                    if not b.Config.Extrapolate then Some (sa.Value, false)
                    else
                        // 用最后两帧估算速度方向，线性外推
                        let beforeLast =
                            b.Snapshots |> List.rev |> List.tail |> List.tryHead
                        match beforeLast with
                        | Some prev ->
                            let span = sa.Time - prev.Time
                            let over = renderTime - sa.Time
                            if span <= epsilon || over <= 0.0 then Some (sa.Value, false)
                            elif over > b.Config.MaxExtrapolation then
                                // 超过外推窗口：用最大外推量估算
                                let maxT = b.Config.MaxExtrapolation / span
                                Some (lerp prev.Value sa.Value (1.0 + maxT), true)
                            else
                                let t = over / span
                                Some (lerp prev.Value sa.Value (1.0 + t), true)
                        | None -> Some (sa.Value, true)
                | None, _ ->
                    // 不应到达（renderTime > first 必然有 a），保险返回最新值
                    Some ((List.last b.Snapshots).Value, false)

    /// 用「最新快照时间 - Delay」作为渲染时间进行采样。
    let sampleAuto (lerp: 'T -> 'T -> float -> 'T)
                   (b: InterpBuffer<'T>)
                   : ('T * bool) option =
        match latest b with
        | None -> None
        | Some last -> sample lerp (last.Time - b.Config.Delay) b

    /// 在 sampleAuto 的基础上顺手 prune 已过期的旧快照（推进到本次渲染时间之前）。
    /// 返回 (新缓冲, 采样结果)。适合每帧调用一次。
    let tick (lerp: 'T -> 'T -> float -> 'T)
             (b: InterpBuffer<'T>)
             : InterpBuffer<'T> * ('T * bool) option =
        match latest b with
        | None -> b, None
        | Some last ->
            let renderTime = last.Time - b.Config.Delay
            let result = sample lerp renderTime b
            // 保留 renderTime 之前的一个锚点即可，更早的可回收
            let pruned = prune renderTime b
            pruned, result
