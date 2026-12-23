module FabPlay.Core.Noise

// ============================================================
// Noise — 种子化的梯度噪声（Perlin）与分形布朗运动（fBm）
// ============================================================
//
// 用途：程序化生成地形高度、云层、星空密度、随机但连续的扰动、特效漂移等。
// 设计原则：
//   * 零外部依赖 — 纯 F# 子集，由 Fable 编译为 JavaScript，Web / 小游戏通用。
//   * 种子化、确定性 — 同一 seed 产生完全相同的序列，可复现关卡 / 地形 / 回放。
//   * 帧率无关 — 纯函数，输入坐标，输出 [-1, 1]（noise）或 [0, 1]（noise01）。
//
// 算法：经典 Ken Perlin 梯度噪声（改进版排列表 + fade 五次平滑）。
// 1D 是 2D 的退化；二者共用同一排列表以保证同一种子下一致。
// 不使用 System.Random，避免可变状态与不可序列化问题。

open FabPlay.Core.Math

/// 噪声发生器（不可变）。内部持有一张由种子打乱的 512 项排列表。
type NoiseGenerator(seed: int) =

    // 用轻量 LCG + Fisher–Yates 从任意整数种子派生排列表（确定性）。
    let perm =
        let p = Array.init 256 id
        let s = uint32 (if seed = 0 then 0x9E3779B9 else seed)
        let mutable state = if s = 0u then 1u else s
        for i in 255 .. -1 .. 1 do
            state <- (state * 1664525u + 1013904223u) &&& 0xFFFFFFFFu
            let j = int (state % uint32 (i + 1))
            let tmp = p.[i]
            p.[i] <- p.[j]
            p.[j] <- tmp
        // 复制到 512，避免索引时取模。
        Array.init 512 (fun i -> p.[i &&& 255])

    let fade t = t * t * t * (t * (t * 6.0 - 15.0) + 10.0)
    let lerpV a b t = a + (b - a) * t

    // 2D 梯度点积：根据哈希低 3 位选择 8 个方向之一。
    let grad2 hash x y =
        match hash &&& 7 with
        | 0 ->  x + y
        | 1 -> -x + y
        | 2 ->  x - y
        | 3 -> -x - y
        | 4 ->  x
        | 5 -> -x
        | 6 ->  y
        | _ -> -y

    // 1D 梯度：哈希决定斜率 ±1 / ±2。
    let grad1 hash x =
        match hash &&& 3 with
        | 0 -> x
        | 1 -> -x
        | 2 -> 2.0 * x
        | _ -> -2.0 * x

    /// 1D Perlin 噪声，输出约 [-1, 1]。
    member _.Noise1D(x: float) =
        let xi = int (floor x) &&& 255
        let xf = x - floor x
        let u = fade xf
        let a = perm.[xi]
        let b = perm.[xi + 1]
        lerpV (grad1 a xf) (grad1 b (xf - 1.0)) u

    /// 2D Perlin 噪声，输出约 [-1, 1]。
    member _.Noise2D(x: float, y: float) =
        let xi = int (floor x) &&& 255
        let yi = int (floor y) &&& 255
        let xf = x - floor x
        let yf = y - floor y
        let u = fade xf
        let v = fade yf

        let aa = perm.[perm.[xi] + yi]
        let ab = perm.[perm.[xi] + yi + 1]
        let ba = perm.[perm.[xi + 1] + yi]
        let bb = perm.[perm.[xi + 1] + yi + 1]

        let x1 = lerpV (grad2 aa xf yf) (grad2 ba (xf - 1.0) yf) u
        let x2 = lerpV (grad2 ab xf (yf - 1.0)) (grad2 bb (xf - 1.0) (yf - 1.0)) u
        lerpV x1 x2 v

    /// 1D 噪声，归一化到 [0, 1]。
    member n.Noise1D01(x: float) = n.Noise1D(x) * 0.5 + 0.5
    /// 2D 噪声，归一化到 [0, 1]。
    member n.Noise2D01(x: float, y: float) = n.Noise2D(x, y) * 0.5 + 0.5

    /// 1D 分形布朗运动（多倍频叠加），输出约 [-1, 1]。
    /// octaves=叠加层数；persistence=每层振幅衰减（0..1）；lacunarity=每层频率倍增。
    member n.Fbm1D(x: float, octaves: int, persistence: float, lacunarity: float) =
        let mutable total = 0.0
        let mutable amplitude = 1.0
        let mutable frequency = 1.0
        let mutable maxAmp = 0.0
        for _ in 1 .. max 1 octaves do
            total <- total + n.Noise1D(x * frequency) * amplitude
            maxAmp <- maxAmp + amplitude
            amplitude <- amplitude * persistence
            frequency <- frequency * lacunarity
        total / maxAmp

    /// 2D 分形布朗运动，输出约 [-1, 1]。
    member n.Fbm2D(x: float, y: float, octaves: int, persistence: float, lacunarity: float) =
        let mutable total = 0.0
        let mutable amplitude = 1.0
        let mutable frequency = 1.0
        let mutable maxAmp = 0.0
        for _ in 1 .. max 1 octaves do
            total <- total + n.Noise2D(x * frequency, y * frequency) * amplitude
            maxAmp <- maxAmp + amplitude
            amplitude <- amplitude * persistence
            frequency <- frequency * lacunarity
        total / maxAmp

    /// 1D fBm，归一化到 [0, 1]（常用高度图 / 概率）。
    member n.Fbm1D01(x, octaves, persistence, lacunarity) =
        n.Fbm1D(x, octaves, persistence, lacunarity) * 0.5 + 0.5
    /// 2D fBm，归一化到 [0, 1]。
    member n.Fbm2D01(x, y, octaves, persistence, lacunarity) =
        n.Fbm2D(x, y, octaves, persistence, lacunarity) * 0.5 + 0.5

// ============================================================
// 模块级便捷函数：默认参数的 fBm
// ============================================================

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Noise =

    /// 常用的「湍流」参数：5 层、振幅衰减 0.5、频率倍增 2.0。
    let defaultOctaves = 5
    let defaultPersistence = 0.5
    let defaultLacunarity = 2.0

    /// 2D 分形噪声 [0,1] 的快捷封装（地形/云层常用）。
    let fbm2D (noise: NoiseGenerator) x y =
        noise.Fbm2D01(x, y, defaultOctaves, defaultPersistence, defaultLacunarity)

    /// 1D 分形噪声 [0,1] 的快捷封装。
    let fbm1D (noise: NoiseGenerator) x =
        noise.Fbm1D01(x, defaultOctaves, defaultPersistence, defaultLacunarity)

    /// 把 [0,1] 噪声按阶梯量化为若干级（用于色块化地形 / 生物群系分界）。
    let quantize (levels: int) (v: float) =
        let n = max 1 levels
        floor (clamp01 v * float n) / float n
