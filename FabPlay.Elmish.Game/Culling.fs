// Culling.fs
// Game 层：视锥裁剪（frustum culling）。
//
// 在 Camera2D.viewBounds 给出的世界可见 AABB 之上，提供：
//   * 可见性判定：AABB / 圆 / 点是否落在相机视野内（含边距 padding）。
//   * 批量过滤：从带包围盒的实体序列中只挑出可见项，减少绘制与计算量。
//   * 可见集合变化：对比两帧可见 id，产出 entered/exited 事件，供加载/卸载/音效使用。
//
// 纯函数 + 不可变数据，契合 Elmish 模型。

namespace FabPlay.Elmish

open FabPlay.Core.Math
open FabPlay.Elmish.GameCamera

/// 裁剪查询参数：相机视野 + 外边距（屏幕外提前量，避免实体刚进视野时才弹出）。
[<Struct>]
type CullView = {
    /// 相机可见世界 AABB（用 Camera2D.viewBounds 取得）。
    Bounds: Rect
    /// 在 Bounds 四周额外扩张的世界单位（正值 = 更宽松、提前判定可见）。
    Padding: float
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module CullView =

    /// 用相机的 viewBounds 构造一个无外边距的裁剪视图。
    let fromCamera (camera: Camera2D) : CullView =
        { Bounds = Camera2D.viewBounds camera; Padding = 0.0 }

    /// 设置外边距（世界单位）。
    let withPadding padding (v: CullView) =
        { v with Padding = padding }

    /// 把 padding 计入后的有效 AABB。
    let expanded (v: CullView) : Rect =
        if v.Padding <= 0.0 then v.Bounds
        else
            { X = v.Bounds.X - v.Padding
              Y = v.Bounds.Y - v.Padding
              W = v.Bounds.W + v.Padding * 2.0
              H = v.Bounds.H + v.Padding * 2.0 }

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Culling =

    /// 矩形是否在视野内（与扩张后的 Bounds 相交即可见）。
    let isRectVisible (view: CullView) (r: Rect) =
        Rect.intersects (CullView.expanded view) r

    /// 圆是否在视野内（圆心到视野矩形最近点的距离 < 半径）。
    let isCircleVisible (view: CullView) (c: Circle) =
        Circle.intersectsRect (CullView.expanded view) c

    /// 点是否在视野内。
    let isPointVisible (view: CullView) (p: Vec2) =
        Rect.containsPoint p (CullView.expanded view)

    /// 从 (id, bounds) 序列中筛出可见项。
    let filterRects (view: CullView) (items: ('id * Rect) seq) : 'id list =
        let box = CullView.expanded view
        items
        |> Seq.choose (fun (id, r) -> if Rect.intersects box r then Some id else None)
        |> List.ofSeq

    /// 从 (id, Circle) 序列中筛出可见项。
    let filterCircles (view: CullView) (items: ('id * Circle) seq) : 'id list =
        let box = CullView.expanded view
        items
        |> Seq.choose (fun (id, c) -> if Circle.intersectsRect box c then Some id else None)
        |> List.ofSeq

    /// 泛型批量过滤：调用方提供「取实体 AABB」函数。
    let filterBy (getBounds: 'item -> Rect) (view: CullView) (items: 'item seq) : 'item list =
        let box = CullView.expanded view
        items
        |> Seq.filter (fun it -> Rect.intersects box (getBounds it))
        |> List.ofSeq

    /// 对比两帧可见 id 集合，返回 (本帧新进入, 本帧离开) 的 id。
    /// 适合做「实体进入视野触发事件 / 离开视野回收资源」。
    let diff (previous: Set<'id>) (current: Set<'id>) : Set<'id> * Set<'id> =
        let entered = Set.difference current previous
        let exited = Set.difference previous current
        entered, exited
