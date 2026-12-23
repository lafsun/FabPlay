// CameraFx.fs
// Game 层：相机镜头效果——震屏（trauma 驱动）与命中顿帧（hit pause）。
//
// 震屏采用经典 trauma 模型：addTrauma 累积 [0,1] 的「紧张度」，每帧按平方衰减；
// 实际偏移/旋转振幅 = trauma^2 * maxAmplitude，再用 Perlin 类噪声（这里用确定性
// 正弦叠加，零额外依赖）做抖动。时间相关以真实秒计，避免被顿帧冻结后震屏也停住。
//
// 命中顿帧：短暂把逻辑时间缩放压到 0（或接近 0），命中瞬间的冲击感。timeScale
// 由消费方在 Game.step 入口读取并乘到 dt 上；本模块不直接修改时钟，保持解耦。

module FabPlay.Elmish.CameraFx

open FabPlay.Core.Math

/// 镜头效果状态（不可变）。
[<NoEquality; NoComparison>]
type CameraFx = {
    /// 震屏紧张度 [0,1]，随时间平方衰减。
    Trauma: float
    /// 震屏衰减速率（每秒减少的 trauma 量）。
    TraumaDecay: float
    /// 最大位置偏移（逻辑像素）。
    MaxShakeOffset: float
    /// 最大角度偏移（弧度）。
    MaxShakeAngle: float
    /// 噪声相位（随真实时间推进）。
    NoisePhase: float
    /// 顿帧剩余时间（秒），>0 时 timeScale 取 PausedScale。
    HitPause: float
    /// 顿帧期间的时间缩放（通常 0；设成 0.05 可做慢动作而非完全冻结）。
    PausedScale: float
    /// 非顿帧时的正常时间缩放（1）。
    NormalScale: float
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module CameraFx =

    /// 创建镜头效果。maxOffset 为最大震屏像素偏移。
    let create maxOffset =
        { Trauma = 0.0
          TraumaDecay = 1.5
          MaxShakeOffset = maxOffset
          MaxShakeAngle = deg2Rad * 6.0
          NoisePhase = 0.0
          HitPause = 0.0
          PausedScale = 0.0
          NormalScale = 1.0 }

    /// 设置震屏衰减速率（每秒 trauma 减量，越大震屏越短促）。
    let withTraumaDecay rate (fx: CameraFx) = { fx with TraumaDecay = max 0.0 rate }
    /// 设置最大震屏角度（弧度）。
    let withMaxShakeAngle rad (fx: CameraFx) = { fx with MaxShakeAngle = rad }
    /// 设置顿帧期间的时间缩放（0 = 完全冻结，0~1 = 慢动作）。
    let withPausedScale scale (fx: CameraFx) = { fx with PausedScale = clamp01 scale }

    /// 叠加震屏紧张度（自动夹到 [0,1]）。amount 0..1，小震传 0.3、大爆炸传 1。
    let addTrauma amount (fx: CameraFx) =
        { fx with Trauma = clamp01 (fx.Trauma + amount) }

    /// 触发命中顿帧。duration 秒（典型 0.04~0.12 秒）。
    let hitPause duration (fx: CameraFx) =
        if duration <= 0.0 then fx
        else { fx with HitPause = max fx.HitPause duration }

    /// 立刻清除所有震屏与顿帧（场景切换/复活时调用）。
    let reset (fx: CameraFx) =
        { fx with Trauma = 0.0; HitPause = 0.0; NoisePhase = 0.0 }

    /// 当前时间缩放（顿帧时为 PausedScale，否则为 1）。
    /// 消费方在逻辑 step 入口：let scaledDt = dt * CameraFx.timeScale fx
    let timeScale (fx: CameraFx) =
        if fx.HitPause > 0.0 then fx.PausedScale else fx.NormalScale

    /// 是否正处于顿帧中。
    let isPaused (fx: CameraFx) = fx.HitPause > 0.0

    /// 推进效果。realDt 为未缩放的真实帧间隔（秒），保证顿帧期间震屏相位仍走。
    /// 返回 (新状态, 本帧相机偏移 XY, 本帧相机角度偏移弧度)。
    let step (realDt: float) (fx: CameraFx) : CameraFx * float * float * float =
        // 噪声相位始终以真实时间推进，避免完全冻结时画面静止
        let phase = fx.NoisePhase + realDt * 35.0
        // trauma 衰减
        let trauma = max 0.0 (fx.Trauma - fx.TraumaDecay * realDt)
        // 顿帧倒计时（按真实时间）
        let hitPause = max 0.0 (fx.HitPause - realDt)
        // 振幅 = trauma^2
        let amp = trauma * trauma
        // 用三个不同频率的正弦组合伪噪声，确定性且零依赖
        let ox = (sin phase * 0.7 + sin (phase * 2.3 + 1.3) * 0.3) * fx.MaxShakeOffset * amp
        let oy = (sin (phase * 1.7 + 5.2) * 0.7 + sin (phase * 2.9 + 2.1) * 0.3) * fx.MaxShakeOffset * amp
        let ang = (sin (phase * 1.1 + 3.7) * 0.6 + sin (phase * 2.5 + 0.4) * 0.4) * fx.MaxShakeAngle * amp
        { fx with Trauma = trauma; HitPause = hitPause; NoisePhase = phase }, ox, oy, ang

    /// 把震屏偏移应用到一个已构建好的相机（直接加在 Position 上、Rotation 叠加）。
    /// 典型用法：每帧 let fx, ox, oy, ang = CameraFx.step realDt fx
    ///               let renderCam = CameraFx.apply ox oy ang cam
    /// 注意：逻辑相机保持不抖，渲染相机才抖，这样碰撞/瞄准不受震屏影响。
    let apply offsetX offsetY angle (cam: FabPlay.Elmish.GameCamera.Camera2D) =
        { cam with Position = FabPlay.Core.Math.Vec2.create (cam.Position.X + offsetX) (cam.Position.Y + offsetY)
                   Rotation = cam.Rotation + angle }
