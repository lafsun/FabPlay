module FabPlay.Elmish.GameCamera

open FabPlay.Core
open FabPlay.Core.Math

// ============================================================
// Camera2D — 2D 相机：位置 / 缩放 / 旋转 / 平滑跟随 / 坐标转换
// ============================================================
//
// 用途：把「世界坐标」映射到游戏的「逻辑视口坐标」（再由引擎的 letterbox
// ViewTransform 映射到物理像素）。相机是不可变值，放进 Model，每帧用
// update 推进；渲染世界层时用 applyToOps 包裹一层 Save/Restore + 变换。
//
// 坐标系：
//   屏幕 = R(rotation) · (world - position) * zoom + viewport/2
//   即相机位置位于视口正中；zoom>1 放大；rotation 为顺时针弧度。
//
// 与引擎的关系：letterbox 已经处理「逻辑分辨率 → 物理像素」的等比缩放，
// Camera 只在逻辑坐标内做世界变换，二者正交、可叠加。
// 纯 F#，不引用任何 JS 库，Web / 小游戏通用。

/// 2D 相机（不可变）。
[<Struct; NoEquality; NoComparison>]
type Camera2D =
    { /// 视口尺寸（逻辑坐标，通常等于 GameConfig.LogicalWidth/Height）。
      ViewW: float
      ViewH: float
      /// 相机对准的世界坐标（将出现在视口中心）。
      Position: Vec2
      /// 缩放（1 = 原始大小，>1 放大）。
      Zoom: float
      /// 顺时针旋转（弧度）。
      Rotation: float
      /// 最小 / 最大缩放钳制。
      MinZoom: float
      MaxZoom: float
      /// 平滑跟随系数（0..1）：1 = 无平滑瞬间到位；越小越缓。
      Smoothing: float }

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Camera2D =

    /// 创建一个相机。viewportW/H 为逻辑视口尺寸。
    let create viewportW viewportH =
        { ViewW = viewportW
          ViewH = viewportH
          Position = Vec2.zero
          Zoom = 1.0
          Rotation = 0.0
          MinZoom = 0.1
          MaxZoom = 64.0
          Smoothing = 1.0 }

    let withPosition (p: Vec2) (c: Camera2D) = { c with Position = p }
    let withZoom zoom (c: Camera2D) =
        { c with Zoom = clamp c.MinZoom c.MaxZoom zoom }
    let withRotation r (c: Camera2D) = { c with Rotation = r }
    let withZoomRange minZ maxZ (c: Camera2D) =
        { c with MinZoom = max 0.0001 minZ
                 MaxZoom = max c.MinZoom maxZ
                 Zoom = clamp c.MinZoom c.MaxZoom c.Zoom }
    /// 设置平滑系数（1 = 瞬间跟随）。
    let withSmoothing s (c: Camera2D) = { c with Smoothing = clamp01 s }

    /// 视口中心。
    let center (c: Camera2D) = Vec2.create (c.ViewW * 0.5) (c.ViewH * 0.5)

    /// 以相对量移动相机。
    let moveBy (delta: Vec2) (c: Camera2D) =
        { c with Position = Vec2.add c.Position delta }

    /// 以乘数缩放（围绕当前值）。
    let zoomBy factor (c: Camera2D) =
        withZoom (c.Zoom * factor) c

    /// 以 target 为注视点，按 smoothing 向其平滑靠近（帧率无关的指数阻尼）。
    /// 适合每帧在 Step 中调用。
    let follow (delta: float) (target: Vec2) (c: Camera2D) =
        let t = 1.0 - (1.0 - c.Smoothing) ** delta
        { c with Position = Vec2.lerp c.Position target t }

    /// 每帧推进（当前无内置时间动画，保留与 follow 组合使用；返回自身）。
    let update _delta (c: Camera2D) = c

    // ----- 坐标转换 -----

    /// 世界坐标 → 屏幕（逻辑视口）坐标。
    let worldToScreen (world: Vec2) (c: Camera2D) : Vec2 =
        let rel = Vec2.sub world c.Position
        let z = c.Zoom
        // 顺时针旋转矩阵：[cos sin; -sin cos]
        let cosA = cos c.Rotation
        let sinA = sin c.Rotation
        let rx = rel.X * cosA + rel.Y * sinA
        let ry = -rel.X * sinA + rel.Y * cosA
        let center = center c
        { X = center.X + rx * z
          Y = center.Y + ry * z }

    /// 屏幕（逻辑视口）坐标 → 世界坐标（worldToScreen 的逆）。
    let screenToWorld (screen: Vec2) (c: Camera2D) : Vec2 =
        let center = center c
        // 先减去视口中心，再除 zoom，再逆旋转（逆时针），再加 position。
        let rx = (screen.X - center.X) / c.Zoom
        let ry = (screen.Y - center.Y) / c.Zoom
        let cosA = cos c.Rotation
        let sinA = sin c.Rotation
        // 逆旋转（顺时针矩阵的转置）
        let wx = rx * cosA - ry * sinA
        let wy = rx * sinA + ry * cosA
        { X = c.Position.X + wx
          Y = c.Position.Y + wy }

    /// 当前相机可见的世界轴对齐包围盒（考虑缩放，忽略旋转以保守取外接范围）。
    /// 用于视锥剔除 / 只渲染可见实体。
    let viewBounds (c: Camera2D) : Rect =
        // 取视口对角线之半作为保守半径，旋转时也能完全覆盖。
        let halfW = c.ViewW * 0.5 / c.Zoom
        let halfH = c.ViewH * 0.5 / c.Zoom
        let r = sqrt (halfW * halfW + halfH * halfH)
        Rect.fromCenter (c.Position.X, c.Position.Y) (r * 2.0) (r * 2.0)

    // ----- 渲染接入 -----
    //
    // Canvas2D 的 Layer 已支持 translate/scale，但不支持旋转。为统一支持
    // position + zoom + rotation，这里生成一段包裹 ops 的变换指令序列：
    //   Save; Translate(到视口中心); Rotate; Scale(zoom); Translate(-pos); ...
    // 这些 Draw op 可拼到世界层 ops 的首尾，或放进一个专用相机层。

    open Fable.Elmish.Canvas2D

    /// 把世界坐标下的绘制 ops 包裹进相机变换（Save/Restore 配对）。
    /// 用法：layer "world" (Camera.applyToOps cam worldOps)。
    let applyToOps (c: Camera2D) (worldOps: Draw list) : Draw list =
        let center = center c
        [ yield Save
          yield Translate(center.X, center.Y)
          if c.Rotation <> 0.0 then yield Rotate(c.Rotation)
          if c.Zoom <> 1.0 then yield Scale(c.Zoom, c.Zoom)
          yield Translate(-c.Position.X, -c.Position.Y)
          yield! worldOps
          yield Restore ]
