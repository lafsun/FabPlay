// Steering.fs
// Core 层：轻量 2D 转向行为（steering behaviors）。
//
// 纯 F# + Vec2，零外部依赖，Fable 可转译。
//
// 每个行为输入一个 SteeringContext（当前位置、速度、最大速度/最大力等），
// 输出一个期望加速度（Vec2）。多个行为可用 blend 加权合成，再由调用方
// 做速度积分（本模块只算力，不直接改状态，保持纯函数）。

namespace FabPlay.Core

open FabPlay.Core.Math

/// 转向行为的上下文：描述一个可移动智能体的当前运动学状态。
[<Struct>]
type SteeringContext = {
    /// 当前位置（世界坐标）。
    Position: Vec2
    /// 当前速度。
    Velocity: Vec2
    /// 最大移动速率（速度长度上限）。
    MaxSpeed: float
    /// 单帧可施加的最大转向力长度（>0）。
    MaxForce: float
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module SteeringContext =

    /// 构造上下文。
    let create (position: Vec2) (velocity: Vec2) maxSpeed maxForce =
        { Position = position
          Velocity = velocity
          MaxSpeed = max 0.0 maxSpeed
          MaxForce = max 0.0 maxForce }

/// 不可变的 wander 状态：相位与抖动目标点。
[<Struct>]
type WanderState = {
    /// 当前漫游目标相对智能体的朝向偏移（在本地坐标，通常是一个圆上的点）。
    Target: Vec2
    /// 漫游圆半径（决定转向幅度）。
    Radius: float
    /// 圆心到智能体的距离（决定前瞻距离）。
    Distance: float
    /// 每帧抖动量（角度抖动的角度，弧度）。
    Jitter: float
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Steering =

    /// 把力截断到 MaxForce 长度内，并确保数值稳定。
    let truncate (ctx: SteeringContext) (force: Vec2) : Vec2 =
        let maxF = ctx.MaxForce
        if maxF <= 0.0 then force
        else
            let lenSq = Vec2.lengthSquared force
            if lenSq <= maxF * maxF then force
            else Vec2.scale (maxF / sqrt lenSq) force

    /// 把一个期望速度向量转换为转向力（desiredVelocity - currentVelocity），
    /// 并截断到 MaxForce。
    let private seekTo (ctx: SteeringContext) (desiredVelocity: Vec2) : Vec2 =
        Vec2.sub desiredVelocity ctx.Velocity |> truncate ctx

    /// 朝目标点靠近（不减速）。
    let seek (target: Vec2) (ctx: SteeringContext) : Vec2 =
        let desired = Vec2.sub target ctx.Position
        let lenSq = Vec2.lengthSquared desired
        if lenSq < epsilon then Vec2.zero
        else
            Vec2.scale (ctx.MaxSpeed / sqrt lenSq) desired
            |> seekTo ctx

    /// 逃离目标点（反方向 seek）。
    let flee (target: Vec2) (ctx: SteeringContext) : Vec2 =
        let away = Vec2.sub ctx.Position target
        let lenSq = Vec2.lengthSquared away
        if lenSq < epsilon then Vec2.zero
        else
            Vec2.scale (ctx.MaxSpeed / sqrt lenSq) away
            |> seekTo ctx

    /// 抵达目标：在减速半径内线性减速到 0，半径外全速接近。
    let arrive (slowingRadius: float) (target: Vec2) (ctx: SteeringContext) : Vec2 =
        let toTarget = Vec2.sub target ctx.Position
        let dist = Vec2.length toTarget
        if dist < epsilon then seekTo ctx Vec2.zero
        else
            let ramp = min 1.0 (dist / max epsilon slowingRadius)
            let speed = ctx.MaxSpeed * ramp
            Vec2.scale (speed / dist) toTarget
            |> seekTo ctx

    /// 追逐一个移动目标：预测其未来位置并 seek。
    /// lookahead 为预测秒数；若距离很近则直接 seek 当前位置。
    let pursue (lookahead: float) (targetPos: Vec2) (targetVel: Vec2) (ctx: SteeringContext) : Vec2 =
        let prediction = Vec2.add targetPos (Vec2.scale lookahead targetVel)
        seek prediction ctx

    /// 规避一个移动目标：朝其预测位置的反方向 flee。
    let evade (lookahead: float) (targetPos: Vec2) (targetVel: Vec2) (ctx: SteeringContext) : Vec2 =
        let prediction = Vec2.add targetPos (Vec2.scale lookahead targetVel)
        flee prediction ctx

    /// 在目标点周围的 arrive 半径外静止、内部不施力（停止抵达）。
    let stopWithin (stopRadius: float) (target: Vec2) (ctx: SteeringContext) : Vec2 =
        let d = Vec2.distance ctx.Position target
        if d <= stopRadius then seekTo ctx (Vec2.scale -1.0 ctx.Velocity)
        else arrive stopRadius target ctx

    /// 推进 wander 状态并返回转向力。
    /// 用随机相位在智能体前方的圆上抖动一个目标点，产生自然的巡游效果。
    /// rng 为当前随机状态，返回 (force, nextWander)。需要确定性时传入受控 Rng。
    let wander (state: WanderState) (ctx: SteeringContext)
               (randomUnit: unit -> float) : Vec2 * WanderState =
        // 在当前目标上加随机抖动
        let jx = (randomUnit () * 2.0 - 1.0) * state.Jitter
        let jy = (randomUnit () * 2.0 - 1.0) * state.Jitter
        let jittered = Vec2.add state.Target { X = jx; Y = jy }
        // 重新投影回漫游圆
        let lenSq = Vec2.lengthSquared jittered
        let onCircle =
            if lenSq < epsilon then { X = state.Radius; Y = 0.0 }
            else Vec2.scale (state.Radius / sqrt lenSq) jittered
        // 把漫游目标放到智能体前方（按当前速度方向；速度为 0 时用任意向前方向）
        let heading =
            let vlenSq = Vec2.lengthSquared ctx.Velocity
            if vlenSq < epsilon then { X = 1.0; Y = 0.0 }
            else Vec2.scale (1.0 / sqrt vlenSq) ctx.Velocity
        let worldTarget =
            Vec2.add ctx.Position (Vec2.add (Vec2.scale state.Distance heading) onCircle)
        let force = seek worldTarget ctx
        force, { state with Target = onCircle }

    /// 创建一个默认 wander 状态（目标点位于漫游圆右侧）。
    let wanderState radius distance jitter =
        { Target = { X = radius; Y = 0.0 }
          Radius = radius
          Distance = distance
          Jitter = jitter }

    // ---------- 群体行为 ----------

    /// 与邻居保持距离：对每个过近的邻居施加远离力。
    /// separationRadius 为期望的最小间距。
    let separate (separationRadius: float) (neighbors: Vec2 seq) (ctx: SteeringContext) : Vec2 =
        let r2 = separationRadius * separationRadius
        let acc =
            (Vec2.zero, neighbors)
            ||> Seq.fold (fun acc n ->
                let away = Vec2.sub ctx.Position n
                let d2 = Vec2.lengthSquared away
                if d2 < epsilon || d2 > r2 then acc
                else
                    // 距离越近排斥越强（按 1/d 加权）
                    let w = 1.0 / sqrt d2
                    Vec2.add acc (Vec2.scale w away))
        let lenSq = Vec2.lengthSquared acc
        if lenSq < epsilon then Vec2.zero
        else
            Vec2.scale (ctx.MaxSpeed / sqrt lenSq) acc
            |> seekTo ctx

    /// 与邻居保持同向（速度对齐）。
    let align (neighbors: Vec2 seq) (ctx: SteeringContext) : Vec2 =
        let count = ref 0
        let sum =
            (Vec2.zero, neighbors)
            ||> Seq.fold (fun acc v ->
                count.Value <- count.Value + 1
                Vec2.add acc v)
        if count.Value = 0 then Vec2.zero
        else
            let avg = Vec2.scale (1.0 / float count.Value) sum
            let lenSq = Vec2.lengthSquared avg
            if lenSq < epsilon then Vec2.zero
            else
                Vec2.scale (ctx.MaxSpeed / sqrt lenSq) avg
                |> seekTo ctx

    /// 朝邻居群体中心靠拢。
    let cohere (neighbors: Vec2 seq) (ctx: SteeringContext) : Vec2 =
        let count = ref 0
        let sum =
            (Vec2.zero, neighbors)
            ||> Seq.fold (fun acc p ->
                count.Value <- count.Value + 1
                Vec2.add acc p)
        if count.Value = 0 then Vec2.zero
        else
            let center = Vec2.scale (1.0 / float count.Value) sum
            seek center ctx

    /// 沿一条路径点列表巡航：朝当前航点 seek，到达切换下一航点。
    /// 航点为 Cell 路径映射到世界的 Vec2 列表；到达半径内视为抵达该航点。
    /// 返回 (转向力, 剩余航点)。到达终点时剩余列表为空、力为 0。
    let followPath (arrivalRadius: float) (waypoints: Vec2 list) (ctx: SteeringContext)
                   : Vec2 * Vec2 list =
        match waypoints with
        | [] -> Vec2.zero, []
        | head :: tail ->
            if Vec2.distanceSquared ctx.Position head <= arrivalRadius * arrivalRadius then
                match tail with
                | [] -> Vec2.zero, []
                | next :: _ -> seek next ctx, tail
            else seek head ctx, waypoints

    /// 加权混合多个转向力：(weight * force) 求和后截断到 MaxForce。
    let blend (weighted: (float * Vec2) seq) (ctx: SteeringContext) : Vec2 =
        let sum =
            (Vec2.zero, weighted)
            ||> Seq.fold (fun acc (w, f) -> Vec2.add acc (Vec2.scale w f))
        truncate ctx sum

    /// 优先级选择：依次尝试给定的「(启用, 力)」序列，返回第一个长度超过
    /// epsilon 的力（截断后）。适合「躲避优先，否则漫游」这类层级式决策。
    let priorityFirst (forces: (bool * Vec2) seq) (ctx: SteeringContext) : Vec2 =
        forces
        |> Seq.tryPick (fun (active, f) ->
            if active && Vec2.lengthSquared f > epsilon then Some (truncate ctx f)
            else None)
        |> Option.defaultValue Vec2.zero

    /// 用一个转向力更新速度（积分一步），返回新速度（已截断到 MaxSpeed）。
    /// 不修改位置，位置积分交给调用方：position <- position + newVelocity * dt。
    let integrateVelocity (dt: float) (force: Vec2) (ctx: SteeringContext) : Vec2 =
        let v = Vec2.add ctx.Velocity (Vec2.scale dt force)
        let lenSq = Vec2.lengthSquared v
        if lenSq <= ctx.MaxSpeed * ctx.MaxSpeed then v
        else Vec2.scale (ctx.MaxSpeed / sqrt lenSq) v
