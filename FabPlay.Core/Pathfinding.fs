// Pathfinding.fs
// Core 层：基于网格的 A* 寻路。
//
// 纯 F# 零依赖，可被 Fable 转译，适配微信/抖音小游戏（无 DOM 依赖）。
//
// 设计：
//   * GridConfig 描述网格尺寸与障碍判定：用 blocked 函数按单元格 (x,y) 询问是否阻挡，
//     避免把整张网格存成数组——调用方可按需从地形/碰撞世界派生。
//   * 支持 4 向（上下左右）与 8 向（含对角，自动防穿墙角：对角两侧均阻挡时不可走）。
//   * 每次 search 返回从起点到终点的单元格路径（含两端），不可达返回 None。
//   * 内部用扁平数组做 g/closed/parent 记录，HashSet 做 openSet 查重，
//     用 ResizeArray 维护二叉堆优先级队列，避免 Map 频繁分配。

namespace FabPlay.Core

open System
open FabPlay.Core.Math

/// 网格坐标。
[<Struct>]
type Cell = { X: int; Y: int }

/// 邻居连通方向。
type NeighborMode =
    | FourDirections
    | EightDirections

/// 寻路网格配置。
type GridConfig = {
    Width: int
    Height: int
    /// 对角线移动代价（EightDirections 时使用）。
    DiagonalCost: float
    /// 直线移动代价。
    StraightCost: float
    /// 某个单元格是否阻挡（不可通行）。
    IsBlocked: int -> int -> bool
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module GridConfig =

    /// 创建一个默认配置（直线代价 1，对角代价 sqrt(2)）。
    let create (width: int) (height: int) (isBlocked: int -> int -> bool) =
        { Width = max 0 width
          Height = max 0 height
          StraightCost = 1.0
          DiagonalCost = Math.Sqrt 2.0
          IsBlocked = isBlocked }

    /// 设定直线/对角代价。
    let withCosts straight diagonal cfg =
        { cfg with StraightCost = straight; DiagonalCost = diagonal }

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Pathfinding =

    // 八方向偏移：(dx, dy, costFlag) 0=直线 1=对角
    let private straightDirs =
        [| (1, 0); (-1, 0); (0, 1); (0, -1) |]
    let private diagDirs =
        [| (1, 1); (1, -1); (-1, 1); (-1, -1) |]

    let private inBounds (cfg: GridConfig) x y =
        x >= 0 && y >= 0 && x < cfg.Width && y < cfg.Height

    let private passable (cfg: GridConfig) x y =
        inBounds cfg x y && not (cfg.IsBlocked x y)

    let private heuristic (ax, ay) (bx, by) =
        let dx = abs (ax - bx)
        let dy = abs (ay - by)
        // 八向 Octile 距离；四向退化为曼哈顿。
        (max dx dy |> float)

    /// 二叉堆最小优先级队列（按 f 升序）。
    /// 元素为 (x, y, f)；允许重复入队，弹出时用 closed 数组判定过期。
    let private popMin (heap: ResizeArray<int * int * float>) =
        let top = heap.[0]
        let last = heap.Count - 1
        heap.[0] <- heap.[last]
        heap.RemoveAt last
        let mutable i = 0
        let mutable cont = true
        while cont && heap.Count > 0 do
            let left = 2 * i + 1
            let right = left + 1
            let mutable smallest = i
            if left < heap.Count && (let _, _, f = heap.[left] in f) < (let _, _, f = heap.[smallest] in f) then
                smallest <- left
            if right < heap.Count && (let _, _, f = heap.[right] in f) < (let _, _, f = heap.[smallest] in f) then
                smallest <- right
            if smallest <> i then
                let tmp = heap.[i]
                heap.[i] <- heap.[smallest]
                heap.[smallest] <- tmp
                i <- smallest
            else cont <- false
        top

    let private push (heap: ResizeArray<int * int * float>) (x, y, f) =
        heap.Add (x, y, f)
        let mutable i = heap.Count - 1
        while i > 0 do
            let parent = (i - 1) / 2
            if (let _, _, fi = heap.[i] in fi) < (let _, _, fp = heap.[parent] in fp) then
                let tmp = heap.[i]
                heap.[i] <- heap.[parent]
                heap.[parent] <- tmp
                i <- parent
            else i <- 0

    let inline private idx (cfg: GridConfig) x y = y * cfg.Width + x

    /// 在网格上执行 A* 搜索。返回从 start 到 goal 的单元格列表（含两端），不可达为 None。
    /// start/goal 越界或落在阻挡格上时返回 None。
    let search (mode: NeighborMode) (start: Cell) (goal: Cell) (cfg: GridConfig) : Cell list option =
        if not (passable cfg start.X start.Y) || not (passable cfg goal.X goal.Y) then None
        elif start.X = goal.X && start.Y = goal.Y then Some [ { X = start.X; Y = start.Y } ]
        else

        let n = cfg.Width * cfg.Height
        let g = Array.create n infinity
        let closed = Array.zeroCreate<bool> n
        // 用扁平 int 编码父节点：px * Width + py，-1 表示无。
        let parent = Array.create n -1

        let si = idx cfg start.X start.Y
        g.[si] <- 0.0
        let openHeap = ResizeArray<int * int * float> 64
        push openHeap (start.X, start.Y, heuristic (start.X, start.Y) (goal.X, goal.Y))

        let goalIndex = idx cfg goal.X goal.Y
        let mutable found = false
        let mutable iterations = 0
        let maxIter = n * 4 // 安全阀，防止异常网格死循环

        while not found && openHeap.Count > 0 && iterations < maxIter do
            iterations <- iterations + 1
            let cx, cy, _ = popMin openHeap
            let ci = idx cfg cx cy
            if closed.[ci] then ()
            else
                closed.[ci] <- true
                if ci = goalIndex then found <- true
                else

                // 直线邻居
                for dx, dy in straightDirs do
                    let nx, ny = cx + dx, cy + dy
                    if passable cfg nx ny then
                        let ni = idx cfg nx ny
                        if not closed.[ni] then
                            let ng = g.[ci] + cfg.StraightCost
                            if ng < g.[ni] then
                                g.[ni] <- ng
                                parent.[ni] <- ci
                                let f = ng + heuristic (nx, ny) (goal.X, goal.Y)
                                push openHeap (nx, ny, f)

                // 对角邻居：禁止从两个阻挡格之间的墙角斜穿
                if mode = EightDirections then
                    for dx, dy in diagDirs do
                        let nx, ny = cx + dx, cy + dy
                        let sideA = passable cfg (cx + dx) cy
                        let sideB = passable cfg cx (cy + dy)
                        if (sideA || sideB) && passable cfg nx ny then
                            let ni = idx cfg nx ny
                            if not closed.[ni] then
                                let ng = g.[ci] + cfg.DiagonalCost
                                if ng < g.[ni] then
                                    g.[ni] <- ng
                                    parent.[ni] <- ci
                                    let f = ng + heuristic (nx, ny) (goal.X, goal.Y)
                                    push openHeap (nx, ny, f)

        if not found then None
        else
            // 回溯父链
            let mutable path = []
            let mutable cur = goalIndex
            while cur <> -1 do
                let x = cur % cfg.Width
                let y = cur / cfg.Width
                path <- { X = x; Y = y } :: path
                cur <- parent.[cur]
            Some path

    /// 便捷重载：4 向搜索。
    let searchFour = search FourDirections

    /// 便捷重载：8 向搜索。
    let searchEight = search EightDirections

/// 把 Cell 路径映射到世界坐标，并剔除近似共线的中间点（线绳拉紧式简化）。
/// epsilon 为叉积容差，越大剔除越激进；cellCenter 通常返回单元格中心世界坐标。
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module PathSmoothing =

    /// 用单元格中心把 Cell 列表转为 Vec2 折线。
    let toWorld (cellSize: float) (originX: float) (originY: float) (path: Cell list) : Vec2 list =
        path
        |> List.map (fun c ->
            { X = originX + (float c.X + 0.5) * cellSize
              Y = originY + (float c.Y + 0.5) * cellSize })

    /// 剔除与前后段近似共线的点：只要某中间点到「前一保留点->后一点」线段的
    /// 叉积距离小于 epsilon，就认为它可被忽略。首尾点始终保留。
    let simplify (epsilon: float) (points: Vec2 list) : Vec2 list =
        match points with
        | [] | [ _ ] | [ _; _ ] -> points
        | _ ->
            let arr = Array.ofList points
            let keep = Array.create arr.Length true
            for i in 1 .. arr.Length - 2 do
                let a = arr.[i - 1]
                let b = arr.[i]
                let c = arr.[i + 1]
                let ab = Vec2.sub b a
                let ac = Vec2.sub c a
                if abs (Vec2.cross ab ac) < epsilon then
                    keep.[i] <- false
            // 第二次扫描：连续被剔除点中可能出现跨段共线，做一次传递闭包式再检查
            // （用保留点之间的实际连线判定），这里用简单的两遍以覆盖常见情况。
            let rec sweep () =
                let mutable changed = false
                let mutable i = 1
                while i < arr.Length - 1 do
                    if keep.[i] then
                        // 找到前一个保留点
                        let mutable j = i - 1
                        while j >= 0 && not keep.[j] do j <- j - 1
                        // 找到后一个保留点
                        let mutable k = i + 1
                        while k < arr.Length && not keep.[k] do k <- k + 1
                        if j >= 0 && k < arr.Length then
                            let a = arr.[j]
                            let b = arr.[i]
                            let c = arr.[k]
                            let ab = Vec2.sub b a
                            let ac = Vec2.sub c a
                            if abs (Vec2.cross ab ac) < epsilon then
                                keep.[i] <- false
                                changed <- true
                    i <- i + 1
                if changed then sweep ()
            sweep ()
            [ for i in 0 .. arr.Length - 1 do if keep.[i] then yield arr.[i] ]

    /// 组合：Cell 路径 -> 世界折线 -> 简化折线。
    let smooth (cellSize: float) (originX: float) (originY: float) (epsilon: float) (path: Cell list) =
        path |> toWorld cellSize originX originY |> simplify epsilon

