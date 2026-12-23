module FabPlay.Elmish.Particles

// ============================================================
// Particles — 轻量粒子系统（爆炸 / 尾迹 / 火花 / 飘字底效）
// ============================================================
//
// 用途：高频、短生命周期的视觉特效。与 Pool 互补：
//   * Pool 管「有身份、有句柄、数量中少」的游戏实体（子弹、敌人）；
//   * Particles 管「无身份、成百上千、每帧整批更新」的视觉粒子。
//
// 设计：
//   * Particle 为 [<Struct>]，字段平铺；ParticleSystem 用「数组 + Count」紧凑存储，
//     活跃粒子排在数组前部 [0, Count)，避免每帧 filter 分配。
//   * 不可变外观：emit / step 返回新系统，内部只复制一次数组再就地紧凑/更新，
//     容量通常数百，单次数组复制成本可忽略。
//   * 纯 F# + 标准 Canvas2D Draw，零第三方依赖；Fable 可转译，小游戏通用。

open FabPlay.Core
open FabPlay.Core.Math

/// 单个粒子（值类型，字段平铺以减少 JS 分配）。
[<Struct; NoEquality; NoComparison>]
type Particle = {
    X: float
    Y: float
    Vx: float
    Vy: float
    /// 剩余生命（秒）。
    Life: float
    /// 总生命（秒），用于计算寿命进度 0..1。
    MaxLife: float
    /// 初始半径。
    Size0: float
    /// 终结半径（线性插值）。
    Size1: float
    /// 旋转角（弧度）。
    Rot: float
    /// 角速度（弧度/秒）。
    Vrot: float
    /// 填充色（CSS 颜色字符串）。
    Color: string
    /// 速度阻尼（每秒速度乘子，0=立即停，1=无阻尼）。
    Drag: float
    /// 重力加速度（像素/秒²，正数向下）。
    Gravity: float
}

/// 粒子系统。用 Particles.empty / Particles.create 构造。
type ParticleSystem = {
    Particles: Particle[]
    /// 活跃粒子数（活跃粒子位于数组前部 [0, Count)）。
    Count: int
}

[<RequireQualifiedAccess>]
module Particles =

    /// 空系统（capacity=0，首次 emit 时自动扩容）。
    let empty : ParticleSystem = { Particles = [||]; Count = 0 }

    /// 预分配 capacity 容量的空系统。
    let create (capacity: int) =
        { Particles = Array.zeroCreate (max 0 capacity); Count = 0 }

    /// 当前存活粒子数。
    let count (sys: ParticleSystem) = sys.Count

    /// 私有：确保数组至少有 n 个容量，返回（可能是新的）数组。
    let private ensureCap (n: int) (arr: Particle[]) =
        if n <= arr.Length then arr
        else
            // 翻倍扩容（至少 16）
            let newCap = max 16 (max n (arr.Length * 2))
            let next = Array.zeroCreate newCap
            Array.blit arr 0 next 0 arr.Length
            next

    /// 发射一个粒子，返回新系统。
    let emit (p: Particle) (sys: ParticleSystem) =
        let arr = ensureCap (sys.Count + 1) sys.Particles
        arr.[sys.Count] <- p
        { Particles = arr; Count = sys.Count + 1 }

    /// 批量发射粒子。
    let emitMany (particles: Particle seq) (sys: ParticleSystem) =
        let arr = ensureCap (sys.Count + (Seq.length particles)) sys.Particles
        let mutable i = sys.Count
        for p in particles do
            arr.[i] <- p
            i <- i + 1
        { Particles = arr; Count = i }

    /// 构造一个粒子（管道友好的辅助，默认无阻尼/无重力、不旋转）。
    let make (x: float) (y: float) (vx: float) (vy: float)
             (life: float) (size: float) (color: string) =
        { X = x; Y = y; Vx = vx; Vy = vy
          Life = life; MaxLife = life
          Size0 = size; Size1 = size
          Rot = 0.0; Vrot = 0.0
          Color = color; Drag = 1.0; Gravity = 0.0 }

    // ---- 管道式字段设置（返回修改后的粒子副本） ----
    let withLifeEnd (size1: float) (p: Particle) = { p with Size1 = size1 }
    let withDrag (drag: float) (p: Particle) = { p with Drag = drag }
    let withGravity (gravity: float) (p: Particle) = { p with Gravity = gravity }
    let withRotation (rot: float) (vrot: float) (p: Particle) =
        { p with Rot = rot; Vrot = vrot }

    /// 以指定初速度大小 + 角度（弧度）覆盖速度分量。
    let withSpeedDir (speed: float) (angle: float) (p: Particle) =
        { p with Vx = cos angle * speed; Vy = sin angle * speed }

    /// 推进所有粒子一帧：积分运动、消耗生命、就地紧凑（死亡粒子被后续存活粒子覆盖）。
    /// 返回新系统。dead 回调可选：每有粒子在本帧生命归零，以其最终状态调用一次
    /// （用于在粒子死亡位置再触发次级特效）。
    let stepWith (onDead: Particle -> unit) (delta: float) (sys: ParticleSystem) =
        if sys.Count = 0 then sys
        else
            // 复制一份再就地更新与紧凑，保持不可变语义
            let arr = Array.copy sys.Particles
            let mutable write = 0
            for i in 0 .. sys.Count - 1 do
                let mutable p = arr.[i]
                if p.Life > 0.0 then
                    let dt = delta
                    // 生命推进
                    p <- { p with Life = p.Life - dt }
                    if p.Life <= 0.0 then
                        onDead p
                    else
                        // 运动积分（先阻尼，再重力，再位移）
                        let dragFactor =
                            if p.Drag >= 1.0 then 1.0 else p.Drag ** dt
                        let vx = p.Vx * dragFactor
                        let vy = p.Vy * dragFactor + p.Gravity * dt
                        p <- { p with
                                X = p.X + vx * dt
                                Y = p.Y + vy * dt
                                Vx = vx; Vy = vy
                                Rot = p.Rot + p.Vrot * dt }
                        arr.[write] <- p
                        write <- write + 1
            { Particles = arr; Count = write }

    /// 无死亡回调的推进。
    let step (delta: float) (sys: ParticleSystem) =
        stepWith ignore delta sys

    /// 枚举所有存活粒子。
    let toSeq (sys: ParticleSystem) =
        seq { for i in 0 .. sys.Count - 1 -> sys.Particles.[i] }

    /// 把存活粒子转为 Canvas2D 绘制指令（圆形，半径随寿命线性变化、透明度随寿命衰减）。
    /// 可直接拼到视图的图层里。
    let toDraws (sys: ParticleSystem) : Fable.Elmish.Canvas2D.Draw list =
        let acc = ResizeArray<Fable.Elmish.Canvas2D.Draw>(sys.Count)
        for i in 0 .. sys.Count - 1 do
            let p = sys.Particles.[i]
            // 寿命进度：0=新生 1=将死
            let t =
                if p.MaxLife <= 0.0 then 1.0
                else 1.0 - p.Life / p.MaxLife
                |> clamp01
            let r = p.Size0 + (p.Size1 - p.Size0) * t
            if r > 0.0 then
                // 末段淡出
                let alpha = if t > 0.7 then (1.0 - t) / 0.3 else 1.0
                acc.Add (Fable.Elmish.Canvas2D.FillCircleA(p.X, p.Y, r, p.Color, clamp01 alpha))
        List.ofSeq acc

// ============================================================
// Emitter — 发射器预设（确定性，线程化 Core.Rng）
// ============================================================
//
// 这些辅助函数一次生成一批参数各异的粒子，返回 (新系统, 推进后的 Rng)。
// 速度 / 寿命 / 尺寸都给一个 [base, base+spread] 的随机区间；颜色可传一个
// 颜色列表随机选取，或单一颜色。所有随机性都来自传入的 Rng，可复现。

/// 发射器参数。
type EmitParams = {
    /// 发射中心 X。
    X: float
    /// 发射中心 Y。
    Y: float
    /// 基础速度（像素/秒）。
    Speed: float
    /// 速度随机增量（最终 [Speed, Speed+SpeedSpread]）。
    SpeedSpread: float
    /// 基础寿命（秒）。
    Life: float
    /// 寿命随机增量。
    LifeSpread: float
    /// 基础半径。
    Size: float
    /// 半径随机增量。
    SizeSpread: float
    /// 终结半径（相对各粒子初始半径的固定值；0 表示与初始一致）。
    EndSize: float
    /// 颜色候选（随机取一个）。
    Colors: string list
    /// 阻尼（每秒速度乘子）。
    Drag: float
    /// 重力。
    Gravity: float
}

[<RequireQualifiedAccess>]
module EmitParams =
    /// 最小参数：中心点 + 单一颜色 + 速度 + 寿命 + 尺寸；其余默认无阻尼/无重力、无 spread。
    let create x y speed life size color =
        { X = x; Y = y; Speed = speed; SpeedSpread = 0.0
          Life = life; LifeSpread = 0.0
          Size = size; SizeSpread = 0.0; EndSize = 0.0
          Colors = [ color ]; Drag = 1.0; Gravity = 0.0 }

    let withSpeedSpread v (p: EmitParams) = { p with SpeedSpread = v }
    let withLifeSpread v (p: EmitParams) = { p with LifeSpread = v }
    let withSizeSpread v (p: EmitParams) = { p with SizeSpread = v }
    let withEndSize v (p: EmitParams) = { p with EndSize = v }
    let withColors colors (p: EmitParams) = { p with Colors = colors }
    let withDrag v (p: EmitParams) = { p with Drag = v }
    let withGravity v (p: EmitParams) = { p with Gravity = v }

[<RequireQualifiedAccess>]
module Emitter =

    /// 私有：用给定 Rng 按 params 造一个粒子（angle 为弧度方向），返回 (粒子, 新 Rng)。
    let private one (prm: EmitParams) (angle: float) rng =
        let sp, r1 = Random.Rng.floatInRange prm.Speed (prm.Speed + prm.SpeedSpread) rng
        let life, r2 = Random.Rng.floatInRange prm.Life (prm.Life + prm.LifeSpread) r1
        let size, r3 = Random.Rng.floatInRange prm.Size (prm.Size + prm.SizeSpread) r2
        let opt, r4 = Random.Rng.tryElement prm.Colors r3
        let color = defaultArg opt ""
        let p =
            Particles.make prm.X prm.Y 0.0 0.0 life size color
            |> Particles.withSpeedDir sp angle
            |> Particles.withDrag prm.Drag
            |> Particles.withGravity prm.Gravity
        let p =
            if prm.EndSize > 0.0 then p |> Particles.withLifeEnd prm.EndSize
            else p
        p, r4

    /// 环形爆发：count 个粒子沿 0..2π 均匀分布，再加一个 ±jitter 弧度的随机抖动。
    /// 返回 (新系统, 推进后的 Rng)。
    let ring (count: int) (jitter: float) (prm: EmitParams) (sys: ParticleSystem) rng =
        let n = max 0 count
        let mutable s = sys
        let mutable r = rng
        for i in 0 .. n - 1 do
            let baseAngle = twoPi * float i / float n
            let j, r2 = Random.Rng.floatInRange -jitter jitter r
            let angle = baseAngle + j
            let p, r3 = one prm angle r2
            s <- Particles.emit p s
            r <- r3
        s, r

    /// 扇形/锥形爆发：以 centerAngle 为中心、向左右各 spreadAngle 弧度内随机发射 count 个粒子。
    let cone (count: int) (centerAngle: float) (spreadAngle: float) (prm: EmitParams) sys rng =
        let n = max 0 count
        let half = spreadAngle
        let mutable s = sys
        let mutable r = rng
        for _ in 1 .. n do
            let off, r2 = Random.Rng.floatInRange -half half r
            let p, r3 = one prm (centerAngle + off) r2
            s <- Particles.emit p s
            r <- r3
        s, r

    /// 定向爆发：所有粒子朝同一方向 angle。
    let burst (count: int) (angle: float) (prm: EmitParams) sys rng =
        cone count angle 0.0 prm sys rng
