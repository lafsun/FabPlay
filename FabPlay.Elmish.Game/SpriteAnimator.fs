// SpriteAnimator.fs
// Game 层：状态驱动的帧动画播放器。
//
// 在 Canvas2DSprite（纯切帧计算）之上补齐运行时能力：
//   * 按「状态键」注册剪辑（idle/run/attack...）
//   * play 切换状态时重置计时
//   * 每帧 step 推进，产出当前帧索引；一次性动画播完返回完成的状态名
//
// 纯 F#，不接触图片/Canvas；frameRect 仍由 SpriteSheet 计算，交给 DrawImage 绘制。

module FabPlay.Elmish.SpriteAnimator

open Fable.Elmish.Canvas2DSprite

/// 一段帧动画剪辑。帧索引从 StartFrame 起连续 FrameCount 帧。
[<NoEquality; NoComparison>]
type AnimationClip = {
    Name: string
    StartFrame: int
    FrameCount: int
    Fps: float
    /// true = 循环；false = 播到末帧停住，step 返回完成。
    Loop: bool
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module AnimationClip =
    /// 创建循环剪辑。
    let loop name startFrame frameCount fps =
        { Name = name; StartFrame = startFrame; FrameCount = max 1 frameCount
          Fps = fps; Loop = true }
    /// 创建一次性剪辑（播完停在末帧并触发完成）。
    let once name startFrame frameCount fps =
        { Name = name; StartFrame = startFrame; FrameCount = max 1 frameCount
          Fps = fps; Loop = false }

/// 动画播放器状态。
[<NoEquality; NoComparison>]
type SpriteAnimator<'state when 'state: comparison> = {
    Clips: Map<'state, AnimationClip>
    Current: 'state option
    Elapsed: float
    /// 已向 step 调用方报告过完成的一次性状态集合，避免每帧重复触发。
    ReportedFinished: Set<'state>
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module SpriteAnimator =

    /// 从 (状态 * 剪辑) 列表创建播放器，初始不播放任何状态。
    let create (clips: ('state * AnimationClip) list) : SpriteAnimator<'state> =
        { Clips = Map.ofList clips
          Current = None
          Elapsed = 0.0
          ReportedFinished = Set.empty }

    /// 注册/覆盖一个状态对应的剪辑。
    let withClip state clip (anim: SpriteAnimator<'state>) =
        { anim with Clips = Map.add state clip anim.Clips }

    /// 当前播放状态（未播放为 None）。
    let state (anim: SpriteAnimator<'state>) = anim.Current

    /// 切换到指定状态。若与当前相同则不重置（allowRestart=false 语义）；
    /// 需要强制重启动画用 restart。
    let play state (anim: SpriteAnimator<'state>) =
        if anim.Current = Some state then anim
        else { anim with Current = Some state; Elapsed = 0.0; ReportedFinished = Set.empty }

    /// 强制（重新）播放某状态，即便它正在播放也从头开始。
    let restart state (anim: SpriteAnimator<'state>) =
        { anim with Current = Some state; Elapsed = 0.0; ReportedFinished = Set.empty }

    /// 停止播放。
    let stop (anim: SpriteAnimator<'state>) =
        { anim with Current = None; Elapsed = 0.0; ReportedFinished = Set.empty }

    /// 当前帧索引（无播放状态返回 0）。
    let frameIndex (anim: SpriteAnimator<'state>) : int =
        match anim.Current with
        | None -> 0
        | Some st ->
            match Map.tryFind st anim.Clips with
            | None -> 0
            | Some clip ->
                if clip.Loop then loopFrame clip.StartFrame clip.FrameCount clip.Fps anim.Elapsed
                else onceFrame clip.StartFrame clip.FrameCount clip.Fps anim.Elapsed

    // 内部辅助：避免与 open 进来的 frameRect 同名冲突，用全限定名调用切帧函数。
    let private sourceRectOf sheet idx =
        Fable.Elmish.Canvas2DSprite.frameRect sheet idx

    /// 当前帧在给定精灵图上的源矩形 (sx,sy,sw,sh)，直接喂 DrawImage。
    let sourceRect (sheet: SpriteSheet) (anim: SpriteAnimator<'state>) =
        sourceRectOf sheet (frameIndex anim)

    /// 推进动画。dt 为秒。返回 (新播放器, 本帧刚完成的一次性状态名列表)。
    /// 循环剪辑永远不会出现在完成列表中；一次性剪辑只在「到达末帧的那一帧」报告一次。
    let step (dt: float) (anim: SpriteAnimator<'state>)
             : SpriteAnimator<'state> * ('state * string) list =
        match anim.Current with
        | None -> anim, []
        | Some st ->
            match Map.tryFind st anim.Clips with
            | None -> anim, []
            | Some clip ->
                if clip.FrameCount <= 1 || clip.Fps <= 0.0 then
                    anim, []
                elif clip.Loop then
                    { anim with Elapsed = anim.Elapsed + dt }, []
                else
                    let newElapsed = anim.Elapsed + dt
                    let lastFrameStart = (float (clip.FrameCount - 1)) / clip.Fps
                    let justFinished =
                        newElapsed >= lastFrameStart
                        && not (Set.contains st anim.ReportedFinished)
                    let reported =
                        if justFinished then Set.add st anim.ReportedFinished
                        else anim.ReportedFinished
                    { anim with Elapsed = newElapsed; ReportedFinished = reported },
                    (if justFinished then [st, clip.Name] else [])
