module FabPlay.Core.Random

// ============================================================
// Random — 确定性、可种子的伪随机数生成器
// ============================================================
//
// 用途：为游戏（弹幕生成、粒子、程序化内容、洗牌等）提供可复现的随机源。
// 设计原则：
//   * 确定性 — 相同种子产生完全相同的随机序列，便于回放、关卡种子、联机同步。
//   * 不可变 — 每次抽样返回 (值, 新 Rng)，可安全放入 Elmish Model 并随更新推进；
//     不使用 System.Random 这类内部可变、不可序列化、无法重放的对象。
//   * 零外部依赖 — 纯 F# 子集，由 Fable 编译为 JavaScript，浏览器与小游戏均可用；
//     不依赖 DOM / Node / 任何 JS 库。
//   * 算法 — mulberry32：32 位状态、周期 2^32、分布质量良好、代码极短，
//     适合游戏用途（非加密安全）。
//
// 典型用法（Elmish update 中）：
//   let r, rng' = Random.floatInRange 100.0 300.0 model.Rng
//   { model with Rng = rng'; SpawnX = r }

open FabPlay.Core.Math

/// 不可变的 32 位随机数生成器状态。持有它即可继续/重放同一条随机序列。
[<Struct; NoEquality; NoComparison>]
type Rng =
    { State: uint32 }

/// Rng 的构造与抽样工具。
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Rng =

    // mulberry32 的 32 位黄金步长。
    let private golden = 0x6D2B79F5u

    /// 用 32 位无符号种子创建 Rng（0 也合法，内部会正常推进）。
    let create (seed: uint32) = { State = seed }

    /// 用带符号整数种子创建 Rng（负种子会被折叠为非零状态）。
    let seed (s: int) =
        let v = uint32 (s &&& 0x7FFFFFFF)
        { State = if v = 0u then 0x9E3779B9u else v }

    /// 用当前时间创建非确定性 Rng。仅用于不需要回放的场合；
    /// Fable 编译后取 JS Date.now()，小游戏环境同样可用。
    let fromClock () =
        let ticks = System.DateTimeOffset.UtcNow.ToUnixTimeMilliseconds()
        seed (int (ticks &&& 0x7FFFFFFFL))

    // 推进一次 32 位状态，返回 (本次输出, 新状态)。
    let private step state =
        let a = state + golden
        let mutable t = (a ^^^ (a >>> 15)) * (1u ||| a)
        t <- (t + ((t ^^^ (t >>> 7)) * (61u ||| t))) ^^^ t
        let out = t ^^^ (t >>> 14)
        out, a

    /// 返回 [0, 1) 区间的 float 与新的 Rng。
    let next rng =
        let out, st = step rng.State
        float out / 4294967296.0, { State = st }

    /// 返回 [lo, hi) 区间的 float 与新的 Rng。
    let floatInRange lo hi rng =
        let v, r = next rng
        lo + v * (hi - lo), r

    /// 返回 [lo, hi] 闭区间内的整数与新的 Rng。
    let intInRange lo hi rng =
        if hi < lo then
            invalidArg (nameof hi) "intInRange: hi 不能小于 lo"
        let v, r = next rng
        let count = uint32 (hi - lo + 1)
        lo + int (uint32 (v * float count) % count), r

    /// 返回 [0, max) 区间（0 ≤ x < max）的非负整数与新的 Rng。
    let intLessThan max rng =
        if max <= 0 then
            invalidArg (nameof max) "intLessThan: max 必须为正整数"
        let v, r = next rng
        int (uint32 (v * float max) % (uint32 max)), r

    /// 以 50% 概率返回 true/false，与新的 Rng。
    let bool rng =
        let v, st = step rng.State
        (v &&& 1u) = 0u, { State = st }

    /// 以概率 p（0..1）返回 true，与新的 Rng。
    let chance p rng =
        let v, r = next rng
        v < p, r

    /// 随机返回 +1.0 或 -1.0，与新的 Rng。
    let sign rng =
        let b, r = bool rng
        (if b then 1.0 else -1.0), r

    /// 返回随机方向上的单位向量（角度均匀分布于 [0, 2π)），与新的 Rng。
    let direction rng =
        let a, r = floatInRange 0.0 twoPi rng
        Vec2.fromAngle a 1.0, r

    /// 返回单位圆盘内的随机点（面积均匀分布），与新的 Rng。
    let inUnitDisc rng =
        let a, r1 = floatInRange 0.0 twoPi rng
        let r2, r2ng = next r1
        let radius = sqrt r2
        { X = cos a * radius; Y = sin a * radius }, r2ng

    /// 从非空列表中等概率选取一个元素；空列表返回 None。
    let tryElement items rng =
        match items with
        | [] -> None, rng
        | _ ->
            let i, r = intLessThan (List.length items) rng
            List.item i items |> Some, r

    /// 按权重随机选取一项：(项 * 权重) 列表，权重须为非负数。
    /// 权重全为 0 或列表为空时返回 None。
    let tryWeighted items rng =
        let total = List.sumBy snd items
        if total <= 0.0 then None, rng
        else
            let threshold, r = floatInRange 0.0 total rng
            let rec pick acc = function
                | [] -> None
                | (value, w) :: rest ->
                    let acc' = acc + w
                    if threshold < acc' then Some value else pick acc' rest
            match pick 0.0 items with
            | Some value -> Some value, r
            | None -> tryElement (List.map fst items) r

    /// Fisher–Yates 洗牌，返回打乱后的新列表（不修改输入）与新的 Rng。
    let shuffle items rng =
        let arr = Array.ofList items
        let rec loop i r =
            if i <= 0 then r
            else
                let j, r' = intLessThan (i + 1) r
                let tmp = arr.[i]
                arr.[i] <- arr.[j]
                arr.[j] <- tmp
                loop (i - 1) r'
        let finalRng = loop (arr.Length - 1) rng
        Array.toList arr, finalRng
