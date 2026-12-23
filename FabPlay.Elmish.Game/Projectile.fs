// Projectile.fs
// Game 层：抛射体/子弹系统（直线与抛物线弹道 + 扫掠命中 + 生命周期）。
//
// 设计：
//   * 不直接依赖 CollisionWorld——碰撞由调用方提供 tryHit 函数，
//     这样子弹既能打 CollisionWorld 里的实体，也能打地形/范围触发器。
//   * 高速子弹防穿透：step 时沿本帧位移做若干段细分扫掠，每段用当前位置探圈。
//   * 不可变：所有移动/移除返回新系统，契合 Elmish。
//   * 'payload 携带伤害/归属等业务数据，命中事件原样回传。

namespace FabPlay.Elmish

open FabPlay.Core.Math

/// 单个抛射体。
[<NoEquality; NoComparison>]
type Projectile<'payload> = {
    /// 位置（圆心）。
    Position: Vec2
    /// 速度（每秒）。
    Velocity: Vec2
    /// 碰撞半径。
    Radius: float
    /// 剩余生命（秒）；到期未命中也会被回收。
    Life: float
    /// 已行进距离（用于射程判断/拖尾）。
    Distance: float
    /// 最大射程；<=0 表示不限。
    MaxRange: float
    /// 重力加速度（每秒每秒，向下为正 Y）；0 表示直线弹。
    Gravity: float
    /// 命中后是否销毁（穿透弹设 false）。
    DieOnHit: bool
    /// 业务数据（伤害值/发射者 id/特效类型等），命中事件原样回传。
    Payload: 'payload
    /// 标签/分组（可选，调用方自行用于过滤）。
    Tag: int
}

/// 一次命中事件：抛射体引用、命中位置、被命中的目标 id 列表（同帧可能多个）。
[<NoEquality; NoComparison>]
type ProjectileHit<'id, 'payload> = {
    Payload: 'payload
    Position: Vec2
    HitIds: 'id list
}

type ProjectileSystem<'id, 'payload when 'id: comparison> = {
    Projectiles: Map<'id, Projectile<'payload>>
    /// 扫掠细分最大段长（像素）：本帧位移超过它会分段探圈，防高速穿透。
    SweepSegment: float
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Projectile =

    /// 创建直线子弹。
    let linear pos velocity radius life payload =
        { Position = pos; Velocity = velocity; Radius = radius; Life = life
          Distance = 0.0; MaxRange = 0.0; Gravity = 0.0
          DieOnHit = true; Payload = payload; Tag = 0 }

    /// 创建受重力影响的抛物线弹。
    let ballistic pos velocity radius life gravity payload =
        { Position = pos; Velocity = velocity; Radius = radius; Life = life
          Distance = 0.0; MaxRange = 0.0; Gravity = gravity
          DieOnHit = true; Payload = payload; Tag = 0 }

    let withMaxRange range (p: Projectile<'payload>) = { p with MaxRange = range }
    let withGravity g (p: Projectile<'payload>) = { p with Gravity = g }
    let withDieOnHit die (p: Projectile<'payload>) = { p with DieOnHit = die }
    let withTag tag (p: Projectile<'payload>) = { p with Tag = tag }

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module ProjectileSystem =

    /// 创建空系统。sweepSegment 为扫掠探圈的最大段长（像素），<=0 用默认 8。
    let empty sweepSegment : ProjectileSystem<'id, 'payload> =
        { Projectiles = Map.empty; SweepSegment = if sweepSegment > 0.0 then sweepSegment else 8.0 }

    let count (sys: ProjectileSystem<'id, 'payload>) = sys.Projectiles.Count
    let contains id (sys: ProjectileSystem<'id, 'payload>) = sys.Projectiles.ContainsKey id

    let tryFind id (sys: ProjectileSystem<'id, 'payload>) =
        Map.tryFind id sys.Projectiles

    /// 发射/添加一个抛射体（id 已存在则覆盖）。
    let spawn id projectile (sys: ProjectileSystem<'id, 'payload>) =
        { sys with Projectiles = Map.add id projectile sys.Projectiles }

    /// 移除指定抛射体。
    let remove id (sys: ProjectileSystem<'id, 'payload>) =
        { sys with Projectiles = Map.remove id sys.Projectiles }

    /// 按谓词批量移除。
    let removeWhere predicate (sys: ProjectileSystem<'id, 'payload>) =
        { sys with Projectiles = sys.Projectiles |> Map.filter (fun _ p -> not (predicate p)) }

    let clear (sys: ProjectileSystem<'id, 'payload>) = { sys with Projectiles = Map.empty }

    let toSeq (sys: ProjectileSystem<'id, 'payload>) = sys.Projectiles |> Map.toSeq

    /// 推进所有抛射体。
    /// dt：逻辑帧间隔（秒）。
    /// tryHit: 位置 -> 半径 -> 当前抛射体 -> 命中的目标 id 列表。
    ///   可对接 CollisionWorld.hitTestShape 或自定义地形检测。返回空列表表示未命中。
    /// 返回：(新系统, 命中事件列表, 本帧因到期/超程被销毁的 id 列表)。
    let step (dt: float)
             (tryHit: Vec2 -> float -> Projectile<'payload> -> 'id list)
             (sys: ProjectileSystem<'id, 'payload>) =
        if dt <= 0.0 then sys, [], []
        else
            let mutable alive = sys.Projectiles
            let hits = ResizeArray<ProjectileHit<'id, 'payload>>()
            let expired = ResizeArray<'id>()
            let dead = ResizeArray<'id>()

            for kvp in sys.Projectiles do
                let id = kvp.Key
                let p0 = kvp.Value
                // 重力更新速度
                let vel =
                    if p0.Gravity = 0.0 then p0.Velocity
                    else Vec2.create p0.Velocity.X (p0.Velocity.Y + p0.Gravity * dt)
                let delta = Vec2.scale dt vel
                let moveLen = Vec2.length delta

                // 计算扫掠段数
                let segments =
                    if sys.SweepSegment <= 0.0 then 1
                    else max 1 (int (ceil (moveLen / sys.SweepSegment)))
                let segDelta =
                    if segments <= 1 then delta
                    else Vec2.scale (1.0 / float segments) delta

                let mutable cur = p0
                let mutable hitIds: 'id list = []
                let mutable hitPos = cur.Position
                let mutable consumed = false
                let mutable seg = 0

                while seg < segments && not consumed do
                    cur <- { cur with Position = Vec2.add cur.Position segDelta }
                    let ids = tryHit cur.Position cur.Radius cur
                    if not (List.isEmpty ids) then
                        hitIds <- ids
                        hitPos <- cur.Position
                        consumed <- true
                    seg <- seg + 1

                // 汇总位移（即便命中也保留命中点位置）
                let newDistance = cur.Distance + moveLen
                let life = cur.Life - dt
                let outOfRange = cur.MaxRange > 0.0 && newDistance >= cur.MaxRange

                if not (List.isEmpty hitIds) then
                    hits.Add { Payload = cur.Payload; Position = hitPos; HitIds = hitIds }
                    if cur.DieOnHit then dead.Add id
                    else
                        // 穿透弹：保留在命中位置继续存活
                        alive <- Map.add id { cur with Velocity = vel
                                                       Distance = newDistance
                                                       Life = life } alive
                elif life <= 0.0 || outOfRange then
                    expired.Add id
                else
                    alive <- Map.add id { cur with Velocity = vel
                                                   Distance = newDistance
                                                   Life = life } alive

            let aliveAfter = (alive, dead) ||> Seq.fold (fun m id -> Map.remove id m)
            { sys with Projectiles = aliveAfter },
            List.ofSeq hits,
            List.ofSeq expired
