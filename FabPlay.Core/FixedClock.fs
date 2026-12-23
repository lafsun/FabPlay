// FixedClock.fs
// Core 层：固定步长逻辑时钟。
//
// 纯 F# 零依赖，Fable 可转译。
//
// 解决的问题：渲染帧率波动会让逻辑帧率也波动，导致物理/碰撞/回放不稳定。
// 固定步长时钟把「真实帧时间」累积起来，按固定 StepSize 切成若干个逻辑步，
// 每步用相同 dt 更新游戏逻辑，渲染时用 alpha（插值因子）做平滑。
//
// 经典 Glenn Fiedler "Fix Your Timestep!" 模型：
//   accumulator += realDeltaTime
//   while accumulator >= stepSize: logicStep(stepSize); accumulator -= stepSize; tick++
//   alpha = accumulator / stepSize   // 渲染插值用 [0,1)
// 带 MaxStepsPerFrame 安全阀，防止断点/卡顿后死亡螺旋。

namespace FabPlay.Core

open FabPlay.Core.Math

/// 固定步长时钟配置。
[<Struct>]
type FixedClockConfig = {
    /// 单个逻辑步的时长（秒），例如 1/60 = 0.0166667。
    StepSize: float
    /// 单帧最多追补的逻辑步数（防止死亡螺旋）。
    MaxStepsPerFrame: int
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module FixedClockConfig =

    /// 60Hz 逻辑帧，单帧最多追 5 步。
    let sixtyHz : FixedClockConfig =
        { StepSize = 1.0 / 60.0; MaxStepsPerFrame = 5 }

    /// 30Hz 逻辑帧，单帧最多追 5 步。
    let thirtyHz : FixedClockConfig =
        { StepSize = 1.0 / 30.0; MaxStepsPerFrame = 5 }

    /// 自定义步长。
    let create stepSize maxStepsPerFrame : FixedClockConfig =
        { StepSize = max epsilon stepSize
          MaxStepsPerFrame = max 1 maxStepsPerFrame }

    /// 设定单帧最大追补步数。
    let withMaxSteps maxSteps (c: FixedClockConfig) =
        { c with MaxStepsPerFrame = max 1 maxSteps }

/// 固定步长时钟运行态（不可变）。
[<Struct>]
type FixedClock = {
    Config: FixedClockConfig
    /// 已累积但尚未消费的真实时间（秒）。
    Accumulator: float
    /// 累计逻辑时间（秒），每步 +StepSize。
    Time: float
    /// 已执行的逻辑帧序号（从 0 开始，第一次 step 后为 1）。
    Tick: uint64
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module FixedClock =

    /// 从零时刻启动一个固定步长时钟。
    let start (config: FixedClockConfig) : FixedClock =
        { Config = config; Accumulator = 0.0; Time = 0.0; Tick = 0UL }

    /// 便捷：用 60Hz 配置启动。
    let startSixtyHz () = start FixedClockConfig.sixtyHz

    /// 当前逻辑时间（秒）。
    let time (c: FixedClock) = c.Time

    /// 当前逻辑帧号。
    let tick (c: FixedClock) = c.Tick

    /// 当前固定步长（秒）。
    let stepSize (c: FixedClock) = c.Config.StepSize

    /// 当前插值因子 alpha = Accumulator / StepSize，范围 [0,1)。
    /// 渲染时用它在「上一逻辑状态」和「当前逻辑状态」之间插值，得到平滑画面。
    let alpha (c: FixedClock) : float =
        if c.Config.StepSize <= epsilon then 0.0
        else c.Accumulator / c.Config.StepSize

    /// 喂入一帧真实时间 delta（秒），推进时钟。
    /// 返回 (新时钟, 本帧应执行的逻辑步数)。
    /// 调用方应按返回的步数 N 次执行逻辑更新（每次 dt = clock.Config.StepSize）。
    /// 时钟内部已把 Time/Tick/Accumulator 更新到位，调用方只需按 N 循环 step 逻辑。
    let update (realDelta: float) (c: FixedClock) : FixedClock * int =
        let dt = max 0.0 realDelta
        let acc = c.Accumulator + dt
        let step = c.Config.StepSize
        if step <= epsilon then
            { c with Accumulator = 0.0 }, 0
        else
            let maxSteps = c.Config.MaxStepsPerFrame
            // 计算本帧能消费多少个完整步（受安全阀限制）。
            let desiredSteps = int (acc / step)
            let steps = min desiredSteps maxSteps
            let consumed = float steps * step
            let newAcc = acc - consumed
            { c with
                Accumulator = newAcc
                Time = c.Time + consumed
                Tick = c.Tick + uint64 steps }, steps

    /// 不改变时钟状态地预估：若喂入 realDelta，会产生多少个逻辑步。
    /// 用于预测/调度（如固定步长下何时触发某事件）。
    let peekSteps (realDelta: float) (c: FixedClock) : int =
        let acc = c.Accumulator + max 0.0 realDelta
        min (int (acc / c.Config.StepSize)) c.Config.MaxStepsPerFrame

    /// 重置时钟到给定时刻（不清配置）。
    let resetTo (time: float) (tick: uint64) (c: FixedClock) : FixedClock =
        { c with Accumulator = 0.0; Time = max 0.0 time; Tick = tick }

    /// 完全重置到初始状态。
    let reset (c: FixedClock) = resetTo 0.0 0UL c
