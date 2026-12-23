// Collision.fs
// 业务层：不可变碰撞世界。
//
// 在 Core 的 Geometry.SpatialHash（宽相粗筛）与 Math.Rect/Circle（精确检测）之上，
// 封装成「登记实体 -> 每帧重建网格 -> 枚举去重碰撞对 / 范围查询」的实用管线。
//
// 设计要点：
//   * 不可变：所有 add/remove/rebuild 返回新的 CollisionWorld，契合 Elmish 模型。
//   * 每帧调用 rebuild：实体位置变化后用其当前包围盒重建一次 SpatialHash 快照，
//     随后多次 pairs/query 复用该快照，避免重复建网格。
//   * 宽相只做 AABB 粗筛，精确检测按形状分派（Rect-Rect / Circle-Circle / Rect-Circle）。
//   * 'id 要求 comparison（用作 Set 去重），通常取实体列表下标或实体主键。

namespace FabPlay.Elmish

open FabPlay.Core.Math
open FabPlay.Core.Geometry

/// 碰撞体形状：轴对齐矩形或圆。
type BodyShape =
    | RectBody of Rect
    | CircleBody of Circle

/// 单个碰撞体：形状 + 可选的用户层标签/分组（用于过滤，0 表示不过滤）。
type Body = {
    Shape: BodyShape
    /// 碰撞分组/层位（位掩码）。pairs 中两个 Body 的 Layer 按位与为 0 时忽略。
    Layer: int
}

/// 不可变碰撞世界。
/// Bodies 持有逻辑形状；Grid 是 rebuild 后按包围盒建好的宽相快照（rebuild 前可能为空）。
type CollisionWorld<'id when 'id: comparison> = {
    CellSize: float
    Bodies: Map<'id, Body>
    Grid: SpatialHash<'id>
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Body =

    /// 用矩形形状构造碰撞体。
    let rect (layer: int) (r: Rect) = { Shape = RectBody r; Layer = layer }

    /// 用圆形形状构造碰撞体。
    let circle (layer: int) (c: Circle) = { Shape = CircleBody c; Layer = layer }

    /// 碰撞体的 AABB 包围盒（圆按其外接正方形）。宽相网格用它登记/查询。
    let bounds (body: Body) : Rect =
        match body.Shape with
        | RectBody r -> r
        | CircleBody c ->
            let d = c.Radius * 2.0
            Rect.fromCenter (c.Center.X, c.Center.Y) d d

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module CollisionWorld =

    /// 网格边长 cellSize 应略大于典型实体尺寸，使每格实体数适中。
    let empty (cellSize: float) : CollisionWorld<'id> =
        { CellSize = max 1.0 cellSize
          Bodies = Map.empty
          Grid = SpatialHash.empty cellSize }

    /// 登记或更新一个碰撞体（不立即重建网格，等下一帧 rebuild）。
    let set (id: 'id) (body: Body) (world: CollisionWorld<'id>) =
        { world with Bodies = Map.add id body world.Bodies }

    /// 移除一个碰撞体。
    let remove (id: 'id) (world: CollisionWorld<'id>) =
        { world with Bodies = Map.remove id world.Bodies }

    /// 当前登记的碰撞体数量。
    let count (world: CollisionWorld<'id>) = world.Bodies.Count

    /// 从当前 Bodies 的包围盒整体重建宽相网格。
    /// 实体移动后每帧调用一次，随后 pairs/query 复用返回的新世界快照。
    let rebuild (world: CollisionWorld<'id>) =
        let items =
            world.Bodies
            |> Map.toSeq
            |> Seq.map (fun (id, body) -> id, Body.bounds body)
        { world with Grid = SpatialHash.build world.CellSize items }

    /// 两个碰撞体的精确相交检测（按形状分派）。
    let private shapesIntersect (a: Body) (b: Body) =
        match a.Shape, b.Shape with
        | RectBody ra, RectBody rb -> Rect.intersects rb ra
        | CircleBody ca, CircleBody cb -> Circle.intersects cb ca
        | RectBody r, CircleBody c
        | CircleBody c, RectBody r -> Circle.intersectsRect r c

    /// 层位过滤：两者 Layer 按位与非 0 才参与碰撞；
    /// 任一方 Layer <= 0 视为「不过滤，与所有人碰撞」。
    let private layerMatch (a: Body) (b: Body) =
        a.Layer <= 0 || b.Layer <= 0 || (a.Layer &&& b.Layer) <> 0

    /// 枚举所有发生精确碰撞的去重 id 对。
    /// 基于宽相邻居做粗筛，再用精确形状检测确认；输出无序对 (a, b)（a < b 不保证，
    /// 但每对仅出现一次）。需在 rebuild 之后调用。
    let pairs (world: CollisionWorld<'id>) : ('id * 'id) list =
        let seen = System.Collections.Generic.HashSet<'id * 'id>()
        let result = ResizeArray<'id * 'id>()
        for kvp in world.Bodies do
            let id = kvp.Key
            let body = kvp.Value
            let candidates = SpatialHash.neighbours id (Body.bounds body) world.Grid
            for other in candidates do
                // 规范化无序对去重：用结构比较保证 (a,b) 与 (b,a) 视为同一键。
                let key =
                    if compare id other <= 0 then (id, other)
                    else (other, id)
                if seen.Add key then
                    match Map.tryFind other world.Bodies with
                    | Some otherBody when layerMatch body otherBody && shapesIntersect body otherBody ->
                        result.Add key
                    | _ -> ()
        List.ofSeq result

    /// 查询与给定 AABB 宽相重叠的候选 id（不做精确检测、含自身需调用方排除）。
    let queryRect (r: Rect) (world: CollisionWorld<'id>) : 'id list =
        SpatialHash.query r world.Grid |> List.distinct

    /// 查询与给定点落在其包围盒内的候选 id（宽相，精确结果需自行精查）。
    let queryPoint (p: Vec2) (world: CollisionWorld<'id>) : 'id list =
        let r = Rect.create p.X p.Y 0.0 0.0
        SpatialHash.query r world.Grid |> List.distinct

    /// 精确检测：返回与给定形状确实相交的所有已登记 id。
    let hitTestShape (layerMask: int) (shape: BodyShape) (world: CollisionWorld<'id>) : 'id list =
        let probe = { Shape = shape; Layer = layerMask }
        let probeBounds = Body.bounds probe
        SpatialHash.query probeBounds world.Grid
        |> List.distinct
        |> List.choose (fun id ->
            match Map.tryFind id world.Bodies with
            | Some b when layerMatch probe b && shapesIntersect probe b -> Some id
            | _ -> None)

    /// 精确检测：返回与给定点（按零尺寸矩形）确实相交的 id。
    let hitTestPoint (layerMask: int) (p: Vec2) (world: CollisionWorld<'id>) =
        hitTestShape layerMask (RectBody (Rect.create p.X p.Y 0.0 0.0)) world
