module FabPlay.Core.Math

// ============================================================
// Math — 零依赖的数学 / 碰撞基础库
// ============================================================
//
// 用途：为 2D 游戏提供向量、几何与碰撞原语。
// 设计原则：
//   * 零外部依赖 — 不引用任何 NuGet 包，纯 F# 子集，
//     由 Fable 编译为 JavaScript 供 Web 游戏直接使用。
//   * 值类型优先 — Vec2 / Rect / Circle 均为 [<Struct>]，
//     避免逐帧产生大量 GC 压力。
//   * 坐标系约定 — Rect 以左上角 (X, Y) 为原点、W/H 为尺寸，
//     与 Canvas2D 绘制 API 一致；中心点版由 Rect.fromCenter 提供。
//   * 碰撞约定 — intersects 系列使用严格不等号（边界相切不算碰撞），
//     与 Demo 中既有 Physics.aabb 行为一致；contains 系列边界计入内部。
//
// 命名：本模块名 Math 会遮蔽 System.Math。调用方可
//   open FabPlay.Core
//   然后以 Math.xxx 使用；若同时需要 System.Math，请使用全限定名。

// ------------------------------------------------------------
// 标量常量
// ------------------------------------------------------------

/// 圆周率。
let pi = System.Math.PI
/// π × 2。
let twoPi = System.Math.PI * 2.0
/// 角度转弧度系数。
let deg2Rad = System.Math.PI / 180.0
/// 弧度转角度系数。
let rad2Deg = 180.0 / System.Math.PI
/// 浮点比较默认容差。
let epsilon = 1e-6

// ------------------------------------------------------------
// 标量工具
// ------------------------------------------------------------

/// 将 v 限制在 [lo, hi] 闭区间。
let inline clamp lo hi v =
    if v < lo then lo
    elif v > hi then hi
    else v

/// 将 v 限制在 [0, 1] 闭区间。
let clamp01 v = clamp 0.0 1.0 v

/// 在 a 与 b 之间按 t（通常 0..1）线性插值；t 不受范围限制，可用于外推。
let lerp a b t = a + (b - a) * t

/// lerp 的逆：返回 v 在 [a, b] 中的归一化位置（未钳制）。
let inverseLerp a b v =
    if b - a = 0.0 then 0.0 else (v - a) / (b - a)

/// 把 [fromLo, fromHi] 区间的值映射到 [toLo, toHi]。
let remap fromLo fromHi toLo toHi v =
    lerp toLo toHi (inverseLerp fromLo fromHi v)

/// 角度（度）转弧度。
let degrees d = d * deg2Rad

/// 弧度转角度（度）。
let radians r = r * rad2Deg

/// 以 maxDelta 为最大单步，将 current 朝 target 靠近；不超过目标。
let approach maxDelta current target =
    if target > current then
        min (current + maxDelta) target
    else
        max (current - maxDelta) target

/// 在 [lo, hi) 半开区间内循环折叠（用于角度、循环滚动）。
let wrap lo hi v =
    let range = hi - lo
    if range = 0.0 then lo
    else lo + ((v - lo) % range + range) % range

/// 判断两个浮点数是否在 epsilon 容差内相等。
let epsilonEquals a b = abs (a - b) <= epsilon

// ------------------------------------------------------------
// Vec2 — 二维向量
// ------------------------------------------------------------

[<Struct; NoEquality; NoComparison>]
type Vec2 =
    { X: float; Y: float }
    static member (+) (a: Vec2, b: Vec2) = { X = a.X + b.X; Y = a.Y + b.Y }
    static member (-) (a: Vec2, b: Vec2) = { X = a.X - b.X; Y = a.Y - b.Y }
    static member (~-) (a: Vec2) = { X = -a.X; Y = -a.Y }
    static member (*) (a: Vec2, s: float) = { X = a.X * s; Y = a.Y * s }
    static member (*) (s: float, a: Vec2) = { X = a.X * s; Y = a.Y * s }
    static member (/) (a: Vec2, s: float) = { X = a.X / s; Y = a.Y / s }

/// Vec2 的构造与运算工具。
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Vec2 =

    /// 原点 (0,0)。
    let zero = { X = 0.0; Y = 0.0 }
    /// 单位向量 (1,1)。
    let one = { X = 1.0; Y = 1.0 }
    /// 水平单位向量 (1,0)。
    let unitX = { X = 1.0; Y = 0.0 }
    /// 垂直单位向量 (0,1)。
    let unitY = { X = 0.0; Y = 1.0 }

    /// 用两个分量构造向量。
    let create x y = { X = x; Y = y }
    /// 由角度（弧度）构造长度为 len（默认 1）的单位方向向量。
    let fromAngle angle len = { X = cos angle * len; Y = sin angle * len }

    /// 加法。
    let add (a: Vec2) (b: Vec2) = { X = a.X + b.X; Y = a.Y + b.Y }
    /// 减法 a - b。
    let sub (a: Vec2) (b: Vec2) = { X = a.X - b.X; Y = a.Y - b.Y }
    /// 取反。
    let neg (a: Vec2) = { X = -a.X; Y = -a.Y }
    /// 逐分量相乘（哈达玛积）。
    let mul (a: Vec2) (b: Vec2) = { X = a.X * b.X; Y = a.Y * b.Y }
    /// 标量乘法。
    let scale s (a: Vec2) = { X = a.X * s; Y = a.Y * s }
    /// 标量除法。
    let divScalar s (a: Vec2) = { X = a.X / s; Y = a.Y / s }

    /// 点积。
    let dot (a: Vec2) (b: Vec2) = a.X * b.X + a.Y * b.Y
    /// 叉积的标量值（ax*by - ay*bx）。
    let cross (a: Vec2) (b: Vec2) = a.X * b.Y - a.Y * b.X

    /// 长度平方（避免开方，常用于比较）。
    let lengthSquared (a: Vec2) = a.X * a.X + a.Y * a.Y
    /// 长度（模）。
    let length (a: Vec2) = sqrt (lengthSquared a)
    /// 两点距离平方。
    let distanceSquared (a: Vec2) (b: Vec2) =
        let dx = a.X - b.X
        let dy = a.Y - b.Y
        dx * dx + dy * dy
    /// 两点距离。
    let distance (a: Vec2) (b: Vec2) = sqrt (distanceSquared a b)

    /// 归一化为单位向量；零向量返回零向量。
    let normalize (a: Vec2) =
        let lenSq = lengthSquared a
        if lenSq <= epsilon then zero
        else
            let len = sqrt lenSq
            { X = a.X / len; Y = a.Y / len }

    /// 方向角（弧度，atan2）。
    let angle (a: Vec2) = atan2 a.Y a.X
    /// 限定长度不超过 max。
    let clampLength max (a: Vec2) =
        let lenSq = lengthSquared a
        if lenSq > max * max then
            let len = sqrt lenSq
            { X = a.X / len * max; Y = a.Y / len * max }
        else a
    /// 分量独立钳制到 [lo, hi]。
    let clamp (lo: Vec2) (hi: Vec2) (v: Vec2) =
        { X = clamp lo.X hi.X v.X; Y = clamp lo.Y hi.Y v.Y }

    /// 逐分量线性插值。
    let lerp (a: Vec2) (b: Vec2) t =
        { X = lerp a.X b.X t; Y = lerp a.Y b.Y t }

    /// 以 maxDelta 为最大单步，将 current 朝 target 移动；不越过目标。
    let moveToward (target: Vec2) maxDelta (current: Vec2) =
        let d = sub target current
        let lenSq = lengthSquared d
        if lenSq = 0.0 || (maxDelta >= 0.0 && lenSq <= maxDelta * maxDelta) then
            target
        else
            add current (scale (maxDelta / sqrt lenSq) d)

    /// 旋转 angle（弧度）。
    let rotate angle (a: Vec2) =
        let c = cos angle
        let s = sin angle
        { X = a.X * c - a.Y * s; Y = a.X * s + a.Y * c }

    /// 按法线反射（n 应为单位向量）。
    let reflect (n: Vec2) (a: Vec2) =
        let d = dot a n
        { X = a.X - 2.0 * d * n.X; Y = a.Y - 2.0 * d * n.Y }

    /// 仅修改 X。
    let withX x (v: Vec2) = { v with X = x }
    /// 仅修改 Y。
    let withY y (v: Vec2) = { v with Y = y }

// ------------------------------------------------------------
// Rect — 轴对齐矩形（左上角原点 + 尺寸）
// ------------------------------------------------------------

[<Struct; NoEquality; NoComparison>]
type Rect =
    { X: float; Y: float; W: float; H: float }
    static member (+) (r: Rect, p: Vec2) = { r with X = r.X + p.X; Y = r.Y + p.Y }
    static member (-) (r: Rect, p: Vec2) = { r with X = r.X - p.X; Y = r.Y - p.Y }

/// Rect 的构造、查询与碰撞工具。
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Rect =

    /// 用左上角坐标与宽高构造。
    let create x y w h = { X = x; Y = y; W = w; H = h }

    /// 以中心点 + 宽高构造。
    let fromCenter (cx, cy) w h =
        { X = cx - w * 0.5; Y = cy - h * 0.5; W = w; H = h }

    /// 左边界。
    let left (r: Rect) = r.X
    /// 右边界。
    let right (r: Rect) = r.X + r.W
    /// 上边界。
    let top (r: Rect) = r.Y
    /// 下边界。
    let bottom (r: Rect) = r.Y + r.H

    /// 水平中心。
    let centerX (r: Rect) = r.X + r.W * 0.5
    /// 垂直中心。
    let centerY (r: Rect) = r.Y + r.H * 0.5
    /// 中心点。
    let center (r: Rect) = { X = centerX r; Y = centerY r }

    /// 宽高的一半（Vec2）。
    let halfExtents (r: Rect) = { X = r.W * 0.5; Y = r.H * 0.5 }

    /// 平移矩形。
    let offset (dx, dy) (r: Rect) =
        { r with X = r.X + dx; Y = r.Y + dy }

    /// 以左上角 X/Y 为新位置，保留宽高。
    let withPosition x y (r: Rect) = { r with X = x; Y = y }
    /// 以中心点定位，保留宽高。
    let withCenter (cx, cy) (r: Rect) =
        { r with X = cx - r.W * 0.5; Y = cy - r.H * 0.5 }
    /// 缩放宽高（以左上角为锚点）。
    let withSize w h (r: Rect) = { r with W = w; H = h }

    /// 矩形内（含边界）是否包含点。
    let containsPoint (p: Vec2) (r: Rect) =
        p.X >= r.X && p.X <= r.X + r.W &&
        p.Y >= r.Y && p.Y <= r.Y + r.H

    /// a 是否完整包含 b（含边界）。
    let containsRect (b: Rect) (a: Rect) =
        b.X >= a.X && b.X + b.W <= a.X + a.W &&
        b.Y >= a.Y && b.Y + b.H <= a.Y + a.H

    /// 两个 AABB 是否相交（边界相切不算）。
    let intersects (b: Rect) (a: Rect) =
        a.X < b.X + b.W && a.X + a.W > b.X &&
        a.Y < b.Y + b.H && a.Y + a.H > b.Y

    /// 返回两个矩形的交集（不相交返回 None）。
    let intersect (b: Rect) (a: Rect) =
        let x1 = max a.X b.X
        let y1 = max a.Y b.Y
        let x2 = min (a.X + a.W) (b.X + b.W)
        let y2 = min (a.Y + a.H) (b.Y + b.H)
        if x2 > x1 && y2 > y1 then
            Some { X = x1; Y = y1; W = x2 - x1; H = y2 - y1 }
        else None

    /// 同时容纳 a、b 的最小矩形（并集外包）。
    let union (b: Rect) (a: Rect) =
        let x1 = min a.X b.X
        let y1 = min a.Y b.Y
        let x2 = max (a.X + a.W) (b.X + b.W)
        let y2 = max (a.Y + a.H) (b.Y + b.H)
        { X = x1; Y = y1; W = x2 - x1; H = y2 - y1 }

    /// 点 p 到矩形 r 的最近点（点在内部则返回该点本身）。
    let closestPoint (p: Vec2) (r: Rect) =
        { X = clamp r.X (r.X + r.W) p.X
          Y = clamp r.Y (r.Y + r.H) p.Y }

// ------------------------------------------------------------
// Circle — 圆（圆心 + 半径）
// ------------------------------------------------------------

[<Struct; NoEquality; NoComparison>]
type Circle =
    { Center: Vec2; Radius: float }

/// Circle 的构造与碰撞工具。
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Circle =

    /// 用圆心分量与半径构造。
    let create x y radius =
        { Center = { X = x; Y = y }; Radius = radius }

    /// 用圆心向量与半径构造。
    let at (center: Vec2) radius = { Center = center; Radius = radius }

    /// 圆内（含边界）是否包含点。
    let containsPoint (p: Vec2) (c: Circle) =
        Vec2.distanceSquared p c.Center <= c.Radius * c.Radius

    /// 两圆是否相交（外切不算）。
    let intersects (b: Circle) (a: Circle) =
        let r = a.Radius + b.Radius
        Vec2.distanceSquared a.Center b.Center < r * r

    /// 圆与 AABB 是否相交（相切不算）。
    let intersectsRect (r: Rect) (c: Circle) =
        let nearest = Rect.closestPoint c.Center r
        let d = Vec2.distanceSquared c.Center nearest
        d < c.Radius * c.Radius

    /// 点 p 到圆 c 的最近点（在圆周上）。
    let closestPoint (p: Vec2) (c: Circle) =
        let d = Vec2.sub p c.Center
        let lenSq = Vec2.lengthSquared d
        if lenSq <= epsilon then
            { X = c.Center.X + c.Radius; Y = c.Center.Y }
        else
            let len = sqrt lenSq
            Vec2.add c.Center (Vec2.scale (c.Radius / len) d)
