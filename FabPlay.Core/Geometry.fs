module FabPlay.Core.Geometry

open FabPlay.Core.Math

// ============================================================
// Geometry — 射线 / 线段 / 凸多边形碰撞与空间分区
// ============================================================
//
// 用途：在 Math.fs 的 Vec2 / Rect / Circle 基础上，补充 2D 游戏常用的
//   射线投射（raycast）、线段几何、凸多边形 SAT 碰撞（含最小平移向量 MTV）、
//   以及用于宽相（broad phase）的均匀网格空间哈希。
//
// 设计原则：
//   * 零外部依赖 — 纯 F# 子集，由 Fable 编译为 JavaScript，Web / 小游戏通用。
//   * 值类型优先 — Ray2 / Segment / RaycastHit 为 [<Struct>]；
//     多边形顶点用数组（按值传入、不在变换中原地修改）。
//   * 碰撞约定 — intersects 系列相切不算；射线 t 取 [0, maxT]；
//     法线 / MTV 方向均指向「从被碰体指向入射体」（用于推开入射体）。
//
// 与 Math.fs 的关系：圆-圆、AABB 等基础检测仍在 Math 模块；
// 本模块只放需要额外几何概念（射线、多边形、SAT、网格）的部分。

// ------------------------------------------------------------
// Ray2 — 射线
// ------------------------------------------------------------

[<Struct; NoEquality; NoComparison>]
type Ray2 =
    { Origin: Vec2
      /// 必须为单位向量；用 create / fromTo 构造可保证归一化。
      Direction: Vec2 }

[<Struct; NoEquality; NoComparison>]
type Segment =
    { A: Vec2; B: Vec2 }

/// 射线命中结果。t 为沿射线方向的距离参数（命中点 = origin + dir * t）。
[<Struct; NoEquality; NoComparison>]
type RaycastHit =
    { /// 沿射线方向的命中距离（>= 0）。
      t: float
      /// 命中点。
      point: Vec2
      /// 命中面的外法线（单位向量），指向射线来源一侧。
      normal: Vec2 }

/// 射线与线段工具。
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Ray2 =

    /// 以原点与方向构造（方向自动归一化；零方向退化为 unitX）。
    let create (origin: Vec2) (direction: Vec2) : Ray2 =
        let lenSq = Vec2.lengthSquared direction
        let dir =
            if lenSq <= epsilon then Vec2.unitX
            else
                let len = sqrt lenSq
                { X = direction.X / len; Y = direction.Y / len }
        { Origin = origin; Direction = dir }

    /// 以「起点 → 经过点」构造射线。
    let fromTo (origin: Vec2) (through: Vec2) =
        create origin (Vec2.sub through origin)

    /// 射线在参数 t 处的点。
    let pointAt (t: float) (r: Ray2) =
        Vec2.add r.Origin (Vec2.scale t r.Direction)

    /// 射线与轴对齐矩形相交（slab 法）。
    /// 返回最近命中；若起点已在矩形内，返回 t=0 与内推法线。
    let hitRect (maxT: float) (rect: Rect) (r: Ray2) : RaycastHit option =
        let invDx = if abs r.Direction.X < epsilon then infinity else 1.0 / r.Direction.X
        let invDy = if abs r.Direction.Y < epsilon then infinity else 1.0 / r.Direction.Y
        let tx1 = (rect.X - r.Origin.X) * invDx
        let tx2 = (rect.X + rect.W - r.Origin.X) * invDx
        let ty1 = (rect.Y - r.Origin.Y) * invDy
        let ty2 = (rect.Y + rect.H - r.Origin.Y) * invDy
        let tminX = min tx1 tx2
        let tmaxX = max tx1 tx2
        let tminY = min ty1 ty2
        let tmaxY = max ty1 ty2
        let tnear = max tminX tminY
        let tfar = min tmaxX tmaxY
        if tfar < 0.0 || tnear > tfar || tnear > maxT then None
        elif tnear < 0.0 then
            // 起点在内部
            Some { t = 0.0
                   point = r.Origin
                   normal = Vec2.zero }
        else
            let normal =
                if tminX > tminY then
                    if r.Direction.X > 0.0 then Vec2.create -1.0 0.0 else Vec2.unitX
                else
                    if r.Direction.Y > 0.0 then Vec2.create 0.0 -1.0 else Vec2.unitY
            Some { t = tnear
                   point = pointAt tnear r
                   normal = normal }

    /// 射线与圆相交（二次方程，取较近正根）。
    let hitCircle (maxT: float) (c: Circle) (r: Ray2) : RaycastHit option =
        let oc = Vec2.sub r.Origin c.Center
        let b = Vec2.dot oc r.Direction
        let cc = Vec2.lengthSquared oc - c.Radius * c.Radius
        // 起点在圆内：命中 t=0，法线退化为零。
        if cc <= 0.0 then
            Some { t = 0.0; point = r.Origin; normal = Vec2.zero }
        else
            let disc = b * b - cc
            if disc < 0.0 then None
            else
                let t = -b - sqrt disc
                if t < 0.0 || t > maxT then None
                else
                    let p = pointAt t r
                    // 外法线：从圆心指向命中点。
                    let n = Vec2.normalize (Vec2.sub p c.Center)
                    Some { t = t; point = p; normal = n }

    /// 射线与线段相交。
    /// 返回命中参数 t（沿射线）；法线为线段左法线（方向 (b-a) 逆时针 90°）归一化。
    let hitSegment (maxT: float) (s: Segment) (r: Ray2) : RaycastHit option =
        let d = Vec2.sub s.B s.A            // 线段方向
        let denom = Vec2.cross r.Direction d
        if abs denom < epsilon then None    // 平行
        else
            let diff = Vec2.sub s.A r.Origin
            let t = Vec2.cross diff d / denom
            let u = Vec2.cross diff r.Direction / denom
            if t < 0.0 || t > maxT || u < 0.0 || u > 1.0 then None
            else
                let p = pointAt t r
                let n = Vec2.normalize (Vec2.create -d.Y d.X)
                Some { t = t; point = p; normal = n }

/// 线段工具。
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Segment =

    /// 构造线段。
    let create a b = { A = a; B = b }

    /// 线段长度平方。
    let lengthSquared (s: Segment) = Vec2.distanceSquared s.A s.B
    /// 线段长度。
    let length (s: Segment) = Vec2.distance s.A s.B

    /// 点 p 到线段的最近点（u 为沿线参数，夹在 [0,1]）。
    let closestPoint (p: Vec2) (s: Segment) =
        let ab = Vec2.sub s.B s.A
        let lenSq = Vec2.lengthSquared ab
        if lenSq <= epsilon then s.A
        else
            let t = clamp01 (Vec2.dot (Vec2.sub p s.A) ab / lenSq)
            Vec2.add s.A (Vec2.scale t ab)

    /// 两条线段是否相交（严格：端点相接不算）。
    let intersects (other: Segment) (s: Segment) =
        let onAxis (p: Vec2) (a: Vec2) (b: Vec2) = Vec2.cross (Vec2.sub b a) (Vec2.sub p a)
        let d1 = onAxis other.A s.A s.B
        let d2 = onAxis other.B s.A s.B
        let d3 = onAxis s.A other.A other.B
        let d4 = onAxis s.B other.A other.B
        ((d1 > 0.0 && d2 < 0.0) || (d1 < 0.0 && d2 > 0.0)) &&
        ((d3 > 0.0 && d4 < 0.0) || (d3 < 0.0 && d4 > 0.0))

// ------------------------------------------------------------
// Polygon — 凸多边形
// ------------------------------------------------------------

/// 凸多边形（顶点按顺序排列，建议逆时针）。
/// 变换类操作返回新数组，不修改输入。
type Polygon = { vertices: Vec2 array }

/// 最小平移向量（Minimum Translation Vector）：
/// 把入射体沿 direction * depth 方向推开即可脱离碰撞。
[<Struct; NoEquality; NoComparison>]
type Mtv =
    { /// 单位方向，指向「入射体应被推开」的方向。
      direction: Vec2
      /// 穿透深度。
      depth: float }

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Polygon =

    /// 以顶点序列构造多边形（不做凸性校验）。
    let create (vertices: Vec2 seq) =
        { vertices = Seq.toArray vertices }

    /// 正 n 边形（中心 center、外接圆半径 radius，首顶点朝上）。
    let regular (center: Vec2) (radius: float) (sides: int) =
        let n = max 3 sides
        [| for i in 0 .. n - 1 ->
            let a = twoPi * float i / float n - pi * 0.5
            Vec2.add center (Vec2.fromAngle a radius) |]
        |> create

    /// 多边形中心（顶点算术平均，非质量中心）。
    let center (p: Polygon) =
        let sum = Array.fold Vec2.add Vec2.zero p.vertices
        let n = float p.vertices.Length
        { X = sum.X / n; Y = sum.Y / n }

    /// 平移多边形，返回新实例。
    let translate (offset: Vec2) (p: Polygon) =
        { vertices = p.vertices |> Array.map (Vec2.add offset) }

    /// 绕 anchor（默认原点）旋转 angle 弧度，返回新实例。
    let rotateAround (anchor: Vec2) (angle: float) (p: Polygon) =
        let c = cos angle
        let s = sin angle
        { vertices =
            p.vertices |> Array.map (fun v ->
                let rel = Vec2.sub v anchor
                Vec2.add anchor { X = rel.X * c - rel.Y * s
                                  Y = rel.X * s + rel.Y * c }) }

    /// 点是否在多边形内（射线法，凸/凹均可）。
    let containsPoint (point: Vec2) (p: Polygon) =
        let verts = p.vertices
        let mutable inside = false
        let mutable j = verts.Length - 1
        for i in 0 .. verts.Length - 1 do
            let vi = verts.[i]
            let vj = verts.[j]
            if ((vi.Y > point.Y) <> (vj.Y > point.Y)) &&
               (point.X < (vj.X - vi.X) * (point.Y - vi.Y) / (vj.Y - vi.Y + epsilon) + vi.X) then
                inside <- not inside
            j <- i
        inside

    /// 计算一条边的左法线并归一化（方向 (b-a) 逆时针旋转 90°）。
    let private edgeNormal a b =
        let e = Vec2.sub b a
        Vec2.normalize (Vec2.create -e.Y e.X)

    /// 将多边形顶点投影到轴上，返回 (min, max)。
    let private project (verts: Vec2 array) (axis: Vec2) =
        let mutable lo = infinity
        let mutable hi = -infinity
        for v in verts do
            let p = Vec2.dot v axis
            if p < lo then lo <- p
            if p > hi then hi <- p
        lo, hi

    /// 两个凸多边形的 SAT 检测。
    /// 返回 Some mtv 时，mtv.direction 指向「把 b 推开远离 a」的方向。
    let intersects (b: Polygon) (a: Polygon) : Mtv option =
        let va, vb = a.vertices, b.vertices
        if va.Length < 3 || vb.Length < 3 then None
        else
            let mutable overlap = infinity
            let mutable smallest = Vec2.zero

            let testAxis (vertsA: Vec2 array) (vertsB: Vec2 array)
                         (edgeA: Vec2) (edgeB: Vec2) =
                let axis = edgeNormal edgeA edgeB
                let minA, maxA = project vertsA axis
                let minB, maxB = project vertsB axis
                if maxA <= minB || maxB <= minA then false
                else
                    let o = min (maxA - minB) (maxB - minA)
                    if o < overlap then
                        overlap <- o
                        // 方向约定：从 a 指向 b，使 b 沿该方向被推开。
                        let centerDelta = Vec2.sub (Array.fold Vec2.add Vec2.zero vertsB)
                                                   (Array.fold Vec2.add Vec2.zero vertsA)
                        smallest <- if Vec2.dot centerDelta axis < 0.0
                                    then Vec2.neg axis else axis
                    true

            let mutable colliding = true
            let mutable i = 0
            while colliding && i < va.Length do
                let j = (i + 1) % va.Length
                if not (testAxis va vb va.[i] va.[j]) then colliding <- false
                i <- i + 1
            let mutable k = 0
            while colliding && k < vb.Length do
                let j = (k + 1) % vb.Length
                if not (testAxis va vb vb.[k] vb.[j]) then colliding <- false
                k <- k + 1

            if colliding then Some { direction = smallest; depth = overlap }
            else None

    /// 凸多边形与圆的 SAT 检测。
    /// 返回 Some mtv 时，mtv.direction 指向「把圆推开远离多边形」的方向。
    let intersectsCircle (circle: Circle) (poly: Polygon) : Mtv option =
        let verts = poly.vertices
        if verts.Length < 3 then None
        else
            let polyCenter = center poly

            // 在一条轴上比较投影并更新最小穿透；返回是否仍相交。
            let testAxis (overlap, smallest) axis =
                let minA, maxA = project verts axis
                let c = Vec2.dot circle.Center axis
                let minB, maxB = c - circle.Radius, c + circle.Radius
                if maxA <= minB || maxB <= minA then None
                else
                    let o = min (maxA - minB) (maxB - minA)
                    if o < overlap then
                        let centerDelta = Vec2.sub circle.Center polyCenter
                        let dir = if Vec2.dot centerDelta axis < 0.0
                                  then Vec2.neg axis else axis
                        Some (o, dir)
                    else Some (overlap, smallest)

            // 1) 多边形各边法线
            let edgeAxes =
                [| for i in 0 .. verts.Length - 1 ->
                    let j = (i + 1) % verts.Length
                    edgeNormal verts.[i] verts.[j] |]

            // 2) 圆心到最近顶点的轴
            let nearest =
                verts |> Array.minBy (fun v -> Vec2.distanceSquared circle.Center v)
            let toNearest = Vec2.sub nearest circle.Center

            let axes =
                if Vec2.lengthSquared toNearest <= epsilon then edgeAxes
                else Array.append edgeAxes [| Vec2.normalize toNearest |]

            let mutable state = Some (infinity, Vec2.zero)
            let mutable i = 0
            while state.IsSome && i < axes.Length do
                state <- testAxis state.Value axes.[i]
                i <- i + 1

            match state with
            | Some (depth, dir) -> Some { direction = dir; depth = depth }
            | None -> None

// ------------------------------------------------------------
// SpatialHash — 均匀网格宽相（broad phase）
// ------------------------------------------------------------
//
// 用途：在大量实体间做碰撞对的粗筛。把每个带包围盒的实体登记到它覆盖的网格
// 单元格中，查询时只遍历同一格内的实体，避免 O(n²) 全比较。
//
// 不可变：SpatialHash<'id> 是某一帧的快照；实体移动后整体重建即可（成本低）。
// 'id 通常用实体在 Model 列表中的下标，要求可做结构比较（用作 Set 元素）。

type SpatialHash<'id when 'id: comparison> =
    { /// 每个网格单元格的边长（世界坐标）。
      cellSize: float
      /// 单元格坐标 (cx, cy) -> 该格内的实体 id 列表。
      cells: Map<int * int, 'id list> }

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module SpatialHash =

    /// 创建一个空网格。
    let empty (cellSize: float) =
        { cellSize = max epsilon cellSize
          cells = Map.empty }

    /// 计算点所在的单元格坐标。
    let private cellOf (size: float) (p: Vec2) =
        int (floor (p.X / size)), int (floor (p.Y / size))

    /// 把一个实体（按其包围盒）登记进网格，返回新网格。
    let add (id: 'id) (bounds: Rect) (grid: SpatialHash<'id>) =
        let size = grid.cellSize
        let minCx, minCy = cellOf size { X = bounds.X; Y = bounds.Y }
        let maxCx, maxCy = cellOf size { X = bounds.X + bounds.W; Y = bounds.Y + bounds.H }
        let mutable cells = grid.cells
        for cy in minCy .. maxCy do
            for cx in minCx .. maxCx do
                let key = (cx, cy)
                let existing = defaultArg (Map.tryFind key cells) []
                cells <- Map.add key (id :: existing) cells
        { grid with cells = cells }

    /// 批量登记实体（items 为 (id, bounds) 序列）。
    let build (cellSize: float) (items: ('id * Rect) seq) =
        Seq.fold (fun g (id, b) -> add id b g) (empty cellSize) items

    /// 查询与给定包围盒重叠的所有候选 id（可能含查询自身及重复，需调用方去重/精查）。
    let query (bounds: Rect) (grid: SpatialHash<'id>) : 'id list =
        let size = grid.cellSize
        let minCx, minCy = cellOf size { X = bounds.X; Y = bounds.Y }
        let maxCx, maxCy = cellOf size { X = bounds.X + bounds.W; Y = bounds.Y + bounds.H }
        let acc = ResizeArray<'id>()
        for cy in minCy .. maxCy do
            for cx in minCx .. maxCx do
                match Map.tryFind (cx, cy) grid.cells with
                | Some ids -> for id in ids do acc.Add id
                | None -> ()
        List.ofSeq acc

    /// 由一个已登记实体的包围盒，枚举与其同格的「其它」id（自动排除自身、去重）。
    /// 适合在遍历实体列表时逐对取出候选做精确碰撞。
    let neighbours (selfId: 'id) (bounds: Rect) (grid: SpatialHash<'id>) : 'id list =
        query bounds grid
        |> List.distinct
        |> List.filter (fun x -> x <> selfId)

