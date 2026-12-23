// Motion.fs
// Game 层：基于 Core.Tween 的多轨道不可变动画播放器。
//
// 解决的问题：单个 Tween<'T> 只管一个值；游戏里常需要同时驱动多个属性
// （位置、缩放、透明度、颜色…），并按名字启动/停止/查询。Motion<'id> 用
// Map 管理多条轨道，每条轨道持有一个擦除后的 Tween<obj> 与运行态，
// step 时统一推进并回收已结束的单次补间，同时产出完成事件。
//
// 注意：为在同一容器中存放不同类型的补间，轨道值类型为 obj；F# 侧由 add 时
// 的调用方自行记录输出类型并在回调里做类型转换（Fable 下 :?> 可用）。
// 若偏好强类型，可直接在 Model 里持有独立 Tween + State，不使用本播放器。

namespace FabPlay.Elmish

open FabPlay.Core
open FabPlay.Core.Tween

/// 一条动画轨道：已擦除类型的补间描述 + 运行态 + 自动回收标记。
/// 内部用 obj 装箱承载任意 Tween<'T> 的当前值。
type MotionTrack = {
    // Tween<obj>：lerp 被包装为对底层具体类型做插值后再装箱。
    Tween: Tween<obj>
    State: State
    /// 单次播放结束后是否自动从 Map 移除（循环补间应设为 false）。
    AutoRemove: bool
}

/// 多轨道动画播放器。'id 要求 comparison（用作 Map 键）。
type Motion<'id when 'id: comparison> = {
    Tracks: Map<'id, MotionTrack>
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Motion =

    /// 空播放器。
    let empty<'id when 'id: comparison> : Motion<'id> = { Tracks = Map.empty }

    /// 当前轨道数量。
    let count (m: Motion<'id>) = m.Tracks.Count

    /// 是否存在某条轨道。
    let contains (id: 'id) (m: Motion<'id>) = m.Tracks.ContainsKey id

    /// 添加（或覆盖）一条轨道。
    /// lerp/from/to 保留具体类型 'T；内部装箱为 obj 轨道。
    let add (id: 'id)
            (autoRemove: bool)
            (tween: Tween<'T>)
            (state: Tween.State)
            (m: Motion<'id>)
            : Motion<'id> =
        // 把 'T lerp 包装成 obj lerp：拆箱 -> 插值 -> 装箱。
        let boxedLerp (a: obj) (b: obj) (t: float) : obj =
            tween.lerp (a :?> 'T) (b :?> 'T) t :> obj
        let boxed: Tween<obj> = {
            from = tween.from :> obj
            to' = tween.to' :> obj
            lerp = boxedLerp
            duration = tween.duration
            delay = tween.delay
            easing = tween.easing
            loops = tween.loops
            pingpong = tween.pingpong
        }
        let track = { Tween = boxed; State = state; AutoRemove = autoRemove }
        { m with Tracks = Map.add id track m.Tracks }

    /// 用初始运行态启动一条补间（覆盖同名轨道）。
    let play (id: 'id) (tween: Tween<'T>) (m: Motion<'id>) =
        add id true tween (init ()) m

    /// 启动一条循环补间（不自动回收，需手动 stop）。
    let loop (id: 'id) (tween: Tween<'T>) (m: Motion<'id>) =
        add id false (loopForever tween) (init ()) m

    /// 移除一条轨道。
    let stop (id: 'id) (m: Motion<'id>) =
        { m with Tracks = Map.remove id m.Tracks }

    /// 清空所有轨道。
    let clear (m: Motion<'id>) = { m with Tracks = Map.empty }

    /// 尝试读取某轨道的当前值（拆箱为 'T）。不存在返回 None。
    let tryValue<'T, 'id when 'id: comparison> (id: 'id) (m: Motion<'id>) : 'T option =
        match Map.tryFind id m.Tracks with
        | Some track ->
            // 取当前值：用 delta=0 推进一次以读取当前进度对应的值（不改变状态）。
            let value, _, _ = update 0.0 track.Tween track.State
            Some (value :?> 'T)
        | None -> None

    /// 读取某轨道当前值，不存在返回给定默认值。
    let valueOrDefault (id: 'id) (defaultValue: 'T) (m: Motion<'id>) : 'T =
        defaultArg (tryValue<'T, 'id> id m) defaultValue

    /// 推进所有轨道 delta 秒。返回 (新播放器, 本帧结束的非循环轨道 id 列表, 所有轨道当前值快照)。
    /// 结束且 AutoRemove 的轨道会被移除；结束事件在移除前产出，便于调用方做收尾。
    let step (delta: float) (m: Motion<'id>) : Motion<'id> * 'id list * Map<'id, obj> =
        let finished = ResizeArray<'id>()
        let values = System.Collections.Generic.Dictionary<'id, obj>()
        let mutable tracks = m.Tracks
        for kvp in m.Tracks |> Map.toSeq do
            let id = fst kvp
            let track = snd kvp
            let value, newState, justFinished = update delta track.Tween track.State
            values.Add(id, value)
            if justFinished then
                finished.Add id
                if track.AutoRemove then
                    tracks <- Map.remove id tracks
                else
                    tracks <- Map.add id { track with State = newState } tracks
            else
                tracks <- Map.add id { track with State = newState } tracks
        let snapshot =
            values
            |> Seq.map (fun kv -> kv.Key, kv.Value)
            |> Map.ofSeq
        { m with Tracks = tracks }, List.ofSeq finished, snapshot
