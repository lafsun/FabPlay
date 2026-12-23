/// 平台无关的游戏装配层：把 Shared 世界规则与渲染 / 镜头特效 / 粒子 / HUD 组合为 Elmish Program。
/// 平台侧只需提供 IStorage / IAudio，再调用 run。
module FabPlay.Demo.Survivor.Game.App

open Elmish
open Fable.Elmish.Canvas2D
open Fable.Elmish.Canvas2DServices
open FabPlay.Core
open FabPlay.Core.Math
open FabPlay.Core.Random
open FabPlay.Elmish.Game
open FabPlay.Elmish.GameCamera
open FabPlay.Elmish.CameraFx
open FabPlay.Elmish.Particles
open FabPlay.Elmish.Hud
open FabPlay.Elmish.AudioBus
open FabPlay.Elmish.Achievements
open FabPlay.Elmish
open FabPlay.Demo.Survivor.Shared
open FabPlay.Demo.Survivor.Shared.World

// ==================== 平台抽象 ====================

/// 平台音频实现接口（Web=WebAudio，小游戏=InnerAudioContext）。
/// 与 Shared 的 Sfx/Bgm 一一对应；本层只负责把 AudioBus.drain 出的命令翻译过来。
type IAudio =
    abstract member PlaySfx: sfx: Sfx -> unit
    abstract member PlayBgm: bgm: Bgm * loop: bool -> unit
    abstract member StopBgm: unit -> unit
    abstract member SetSfxVolume: v: float -> unit
    abstract member SetBgmVolume: v: float -> unit
    abstract member SetMuted: muted: bool -> unit

// ==================== Game Model ====================

/// 引擎外层 model（游戏规则在 .Shared 里，视觉/镜头/粒子为本层持有）。
type GameModel = {
    Shared: Model
    Fx: CameraFx
    /// 本帧渲染用的震屏偏移/角度（由 step 算出，供 view 使用）。
    ShakeOx: float
    ShakeOy: float
    ShakeAng: float
    /// Game 层粒子/特效专用 RNG（与 Shared 的世界 RNG 分离，互不污染确定性）。
    FxRng: Rng
    Particles: ParticleSystem
    Floats: FloatTextSystem
    /// 自启动累计的真实秒数（用于成就 evaluate 的 tick，取整为 uint64 帧计数）。
    TickCount: uint64
    /// 本帧新解锁的成就（用于右上角弹出提示）。
    AchievementToast: string * float   // (名称, 剩余显示秒)
}

// ==================== 常量 ====================

let private logicalW = ViewW
let private logicalH = ViewH

// ==================== 工具：玩家输入翻译 ====================

let private toInputState (input: Input) : InputState =
    let mx =
        (if input.IsDown "arrowleft" || input.IsDown "a" then -1.0 else 0.0)
        + (if input.IsDown "arrowright" || input.IsDown "d" then 1.0 else 0.0)
    let my =
        (if input.IsDown "arrowup" || input.IsDown "w" then -1.0 else 0.0)
        + (if input.IsDown "arrowdown" || input.IsDown "s" then 1.0 else 0.0)
    { MoveX = mx; MoveY = my }

// ==================== 粒子 / 飘字反馈 ====================

let private hitColor isCrit = if isCrit then "#ffd54f" else "#ffffff"

let private spawnHitParticles (pos: Vec2) (isCrit: bool) rng (sys: ParticleSystem) =
    let count = if isCrit then 9 else 5
    let prm =
        EmitParams.create pos.X pos.Y (if isCrit then 200.0 else 130.0) 0.28
            (if isCrit then 4.0 else 2.6) (hitColor isCrit)
        |> EmitParams.withSpeedSpread 70.0
        |> EmitParams.withLifeSpread 0.18
        |> EmitParams.withSizeSpread (if isCrit then 2.0 else 1.2)
        |> EmitParams.withEndSize 0.2
        |> EmitParams.withDrag 0.86
    Emitter.ring count 0.5 prm sys rng

let private spawnDeathParticles (pos: Vec2) rng (sys: ParticleSystem) =
    let prm =
        EmitParams.create pos.X pos.Y 210.0 0.42 4.5 "#ef5350"
        |> EmitParams.withSpeedSpread 90.0
        |> EmitParams.withLifeSpread 0.25
        |> EmitParams.withSizeSpread 2.0
        |> EmitParams.withEndSize 0.4
        |> EmitParams.withDrag 0.88
    Emitter.ring 16 0.6 prm sys rng

let private spawnPickupParticles (pos: Vec2) rng (sys: ParticleSystem) =
    let prm =
        EmitParams.create pos.X pos.Y 90.0 0.3 2.6 "#7ee787"
        |> EmitParams.withSpeedSpread 40.0
        |> EmitParams.withLifeSpread 0.15
        |> EmitParams.withSizeSpread 1.0
        |> EmitParams.withEndSize 0.3
        |> EmitParams.withDrag 0.85
    Emitter.ring 5 0.5 prm sys rng

// ==================== 音频命令派发 ====================

let private drainAudio (audio: IAudio) (m: Model) : Model =
    let cmds, bus = AudioBus.drain m.Audio
    for cmd in cmds do
        match cmd with
        | PlaySfx s -> audio.PlaySfx s
        | PlayBgm (b, loop) -> audio.PlayBgm (b, loop)
        | StopBgm -> audio.StopBgm ()
        | PauseAll -> audio.SetMuted true
        | ResumeAll -> audio.SetMuted false
        | SetSfxVolume v -> audio.SetSfxVolume v
        | SetBgmVolume v -> audio.SetBgmVolume v
        | SetMuted muted -> audio.SetMuted muted
    { m with Audio = bus }

// ==================== 存档 ====================

let private persistBest (storage: IStorage) (m: Model) =
    if m.Time > m.BestTime then storage.Set("survivor.bestTime", string m.Time)
    if m.Kills > m.BestKills then storage.Set("survivor.bestKills", string m.Kills)

// ==================== GameConfig 装配 ====================

let makeConfig (storage: IStorage) (audio: IAudio) (canvasId: string) : GameConfig<GameModel, Msg> =

    let init () : GameModel * Cmd<Msg> =
        let shared = World.initial storage
        { Shared = shared
          Fx = CameraFx.create 14.0
          ShakeOx = 0.0; ShakeOy = 0.0; ShakeAng = 0.0
          FxRng = Rng.fromClock ()
          Particles = Particles.create 256
          Floats = FloatTextSystem.create 64
          TickCount = 0UL
          AchievementToast = ("", 0.0) },
        Cmd.none

    let step (frame: Frame) (gm: GameModel) : GameModel * Cmd<Msg> =
        let realDt = frame.Delta
        let mutable fxRng = gm.FxRng

        // 1. 瞬时按键：暂停/恢复
        let sharedAfterKey =
            if frame.Input.JustPressed "escape" || frame.Input.JustPressed "p" then
                match gm.Shared.Phase with
                | Playing -> World.update Pause gm.Shared
                | Paused -> World.update Resume gm.Shared
                | _ -> gm.Shared
            else gm.Shared

        // 2. 镜头特效：用真实 dt 推进，取出本帧震屏/顿帧
        let fx0, ox, oy, ang = CameraFx.step realDt gm.Fx
        let scaledDt = realDt * CameraFx.timeScale fx0

        // 3. 推进世界（仅在 Playing 阶段；LevelUp/Paused 时 World.step 内部短路）
        let input = toInputState frame.Input
        let sharedStepped, events = World.step scaledDt input sharedAfterKey

        // 4. 根据事件累积镜头特效
        let fx1 =
            fx0
            |> CameraFx.addTrauma events.Trauma
            |> CameraFx.hitPause events.HitPause

        // 5. 粒子 / 飘字反馈
        let mutable particles = gm.Particles
        let mutable floats = gm.Floats
        // 命中粒子 + 飘字
        for (pos, isCrit) in events.Hits do
            let sys, r2 = spawnHitParticles pos isCrit fxRng particles
            particles <- sys; fxRng <- r2
            let color = if isCrit then "#ffd54f" else "#ffffff"
            let text = if isCrit then "暴击!" else "命中"
            floats <- floats |> FloatTextSystem.spawn text pos.X (pos.Y - 8.0) color "bold 13px sans-serif" -32.0 0.55
        // 死亡爆炸
        for pos in events.Bursts do
            let sys, r2 = spawnDeathParticles pos fxRng particles
            particles <- sys; fxRng <- r2
            floats <- floats |> FloatTextSystem.spawn "+1" pos.X (pos.Y - 10.0) "#ef9a9a" "bold 12px sans-serif" -28.0 0.6
        // 拾取粒子
        for pos in events.Pickups do
            let sys, r2 = spawnPickupParticles pos fxRng particles
            particles <- sys; fxRng <- r2

        // 6. 粒子 / 飘字自身时间推进（顿帧时也要走，用真实 dt）
        particles <- Particles.step realDt particles
        floats <- FloatTextSystem.step realDt floats

        // 7. 成就检测（仅在 Playing/Victory/GameOver 时）
        let tick = gm.TickCount + 1UL
        let sharedForAch = sharedStepped
        let ach2, newly = AchievementSystem.evaluate tick sharedForAch.Achievements
        let toast =
            match newly with
            | def :: _ -> (def.Name, 3.0)
            | [] ->
                let name, t = gm.AchievementToast
                if t > 0.0 then (name, max 0.0 (t - realDt)) else ("", 0.0)
        let sharedFinal = { sharedForAch with Achievements = ach2 }

        // 8. 游戏结束 / 胜利时写存档
        if sharedFinal.Phase = GameOver || sharedFinal.Phase = Victory then
            if sharedAfterKey.Phase = Playing then
                persistBest storage sharedFinal

        // 9. 把 AudioBus 命令翻译为平台音频调用
        let sharedFinal = drainAudio audio sharedFinal

        { gm with
            Shared = sharedFinal
            Fx = fx1
            ShakeOx = ox; ShakeOy = oy; ShakeAng = ang
            FxRng = fxRng
            Particles = particles
            Floats = floats
            TickCount = tick
            AchievementToast = toast },
        Cmd.none

    let update (msg: Msg) (gm: GameModel) : GameModel * Cmd<Msg> =
        let shared = World.update msg gm.Shared
        // 开始 / 返回菜单时重置镜头、特效 RNG 与粒子
        let fx, fxRng, particles, floats =
            match msg with
            | Start | Restart | ToMenu ->
                CameraFx.reset gm.Fx, Rng.fromClock (), Particles.create 256, FloatTextSystem.create 64
            | _ -> gm.Fx, gm.FxRng, gm.Particles, gm.Floats
        let shared =
            match msg with
            | Start | Restart | Resume | Pause | ChooseUpgrade _ -> drainAudio audio shared
            | _ -> shared
        { gm with Shared = shared; Fx = fx; FxRng = fxRng; Particles = particles; Floats = floats }, Cmd.none

    // ---------- 视图 ----------

    let view (ctx: Browser.Types.CanvasRenderingContext2D) (gm: GameModel)
             : Layer list * ButtonDef<Msg> list =
        let m = gm.Shared

        // 渲染相机：逻辑相机 + 本帧震屏偏移 / 角度（step 中已推进，直接取用）
        let renderCam = CameraFx.apply gm.ShakeOx gm.ShakeOy gm.ShakeAng m.Camera

        // ---------- 世界层（受相机变换） ----------
        // 惰性构造：冻结相位下由 memoLayer 缓存，build 只在进入该相位的首帧调用一次
        let buildWorld () =
            [
                // 竞技场地面（圆形）
                yield FillCircle(0.0, 0.0, ArenaRadius, "#15172a")
                yield StrokeCircle(0.0, 0.0, ArenaRadius, "#3a3f6b", 4.0)
                // 竞技场装饰网格圈
                for r in [200.0; 400.0; 600.0; 800.0] do
                    yield StrokeCircle(0.0, 0.0, r, "rgba(255,255,255,0.04)", 1.0)

                // 经验宝石
                for g in m.Gems do
                    let c = match g.Value with 7 -> "#60efff" | 3 -> "#7ee787" | _ -> "#a5d6a7"
                    yield FillCircleA(g.Pos.X, g.Pos.Y, g.Radius, c, 0.35)  // 磁吸光环
                    yield FillCircle(g.Pos.X, g.Pos.Y, g.Radius * 0.6, c)

                // 子弹（黄色小圆 + 朝向亮线）
                for kvp in m.Bullets.Projectiles do
                    let b = kvp.Value
                    yield FillCircle(b.Position.X, b.Position.Y, b.Radius, "#ffe082")
                    let tail = Vec2.sub b.Position (Vec2.scale 0.02 b.Velocity)
                    yield FillCircle(tail.X, tail.Y, b.Radius * 0.55, "#fff8e1")

                // 敌人
                for e in m.Enemies |> Map.toSeq |> Seq.map snd do
                    let hpRatio =
                        let maxhp = Stats.get "maxHp" e.Stats
                        if maxhp <= 0.0 then 0.0 else e.Stats.Hp / maxhp
                    let color =
                        if e.HitFlash > 0.0 then "#ffffff"
                        else
                            match e.Kind with
                            | Grunt -> "#e57373" | Fast -> "#ffb74d" | Tank -> "#ba68c8"
                    yield FillCircle(e.Pos.X, e.Pos.Y, e.Radius, color)
                    // 描边
                    yield StrokeCircle(e.Pos.X, e.Pos.Y, e.Radius, "rgba(0,0,0,0.35)", 2.0)
                    // 血条（头顶）
                    if hpRatio < 0.999 then
                        let bw = e.Radius * 2.0
                        let bx = e.Pos.X - e.Radius
                        let by = e.Pos.Y - e.Radius - 8.0
                        yield FillRect(bx, by, bw, 3.0, "rgba(0,0,0,0.5)")
                        yield FillRect(bx, by, bw * hpRatio, 3.0, "#ff6b6b")

                // 玩家
                let p = m.Player
                let pColor = if p.Invuln > 0.0 && int (p.Invuln * 20.0) % 2 = 0 then "#90caf9" else "#42a5f5"
                yield FillCircle(p.Pos.X, p.Pos.Y, p.Radius, pColor)
                yield StrokeCircle(p.Pos.X, p.Pos.Y, p.Radius, "#0d47a1", 2.0)
                // 朝向指示（小三角）
                let fx = p.Pos.X + cos p.Facing * (p.Radius + 6.0)
                let fy = p.Pos.Y + sin p.Facing * (p.Radius + 6.0)
                yield FillCircle(fx, fy, 3.5, "#bbdefb")

                // 粒子
                yield! Particles.toDraws gm.Particles
                // 飘字（世界坐标）
                yield! FloatTextSystem.toDraw gm.Floats
            ]
        // Playing：每帧都变 → layerDirty 每帧构造+重画；
        // 冻结相位（暂停/升级/结算/胜利/菜单）：世界已静止，memo 以 RunId+Phase 为键，
        // 首帧把定格世界（含相机）光栅化进离屏画布，之后连构造都跳过（分层纪律第 3 条）。
        let worldLayer =
            if m.Phase = Playing then
                layerDirty "world" (Camera2D.applyToOps renderCam (buildWorld ()))
            else
                memoLayer "world" (sprintf "frozen-%d-%A" m.RunId m.Phase)
                    (fun () -> Camera2D.applyToOps renderCam (buildWorld ()))

        // ---------- HUD 层（屏幕坐标） ----------
        // 惰性构造：冻结相位下由 memoLayer 缓存，血/经验/时间/击杀/小地图/成就弹窗全部定格
        let buildHud () =
            let hpRatio =
                let maxhp = Stats.get "maxHp" m.Player.Stats
                if maxhp <= 0.0 then 0.0 else m.Player.Stats.Hp / maxhp
            let xpRatio =
                if m.XpNext <= 0 then 0.0 else float m.Xp / float m.XpNext

            let hpBar =
                Bar.create 16.0 16.0 240.0 18.0
                |> Bar.withValue hpRatio
                |> Bar.withDangerTint true
                |> Bar.withColors "rgba(0,0,0,0.55)" "#3ad66b"
                |> Bar.withBorder "#000" 2.0
                |> Bar.withRadius 4.0
            let xpBar =
                Bar.create 16.0 38.0 240.0 10.0
                |> Bar.withValue xpRatio
                |> Bar.withColors "rgba(0,0,0,0.55)" "#7e57c2"
                |> Bar.withBorder "#000" 1.0
                |> Bar.withRadius 3.0

            let hudOps =
                [
                    yield! Bar.toDraw hpBar
                    yield! Bar.toDraw xpBar
                    // HP 数值
                    yield FillText(sprintf "HP %.0f / %.0f" m.Player.Stats.Hp (Stats.get "maxHp" m.Player.Stats),
                                   18.0, 18.0, "bold 12px sans-serif", "#ffffff", "left", "top")
                    // 等级
                    yield FillText(sprintf "Lv.%d" m.Level, 270.0, 34.0, "bold 14px sans-serif", "#ffd54f", "left", "top")

                    // 计时器（顶部居中）
                    let remain = max 0.0 (SurvivalGoal - m.Time)
                    let timerText =
                        if m.Phase = Victory then "00:00"
                        else sprintf "%02d:%02d" (int remain / 60) (int remain % 60)
                    yield OutlineText(timerText, logicalW / 2.0, 14.0, "bold 30px sans-serif",
                                      "#ffffff", "#000000", "center", "top", 4.0)

                    // 击杀数（右上）
                    yield OutlineText(sprintf "Kills  %d" m.Kills, logicalW - 18.0, 16.0,
                                      "bold 16px sans-serif", "#ffccbc", "#000", "right", "top", 3.0)
                    yield FillText(sprintf "Best  %.0f\" / %d" m.BestTime m.BestKills,
                                   logicalW - 18.0, 38.0, "12px sans-serif", "#b0bec5", "right", "top")

                    // 成就弹窗
                    let toastName, toastT = gm.AchievementToast
                    if toastT > 0.0 then
                        let alpha = if toastT < 0.5 then toastT * 2.0 else 1.0
                        let bx = logicalW - 280.0
                        let by = logicalH - 70.0
                        yield SetAlpha alpha
                        yield FillRoundRect(bx, by, 264.0, 54.0, 6.0, "rgba(0,0,0,0.7)")
                        yield StrokeRoundRect(bx, by, 264.0, 54.0, 6.0, "#ffd54f", 2.0)
                        yield FillText("成就解锁", bx + 14.0, by + 8.0, "bold 12px sans-serif", "#ffd54f", "left", "top")
                        yield FillText(toastName, bx + 14.0, by + 26.0, "bold 16px sans-serif", "#ffffff", "left", "top")
                        yield ResetAlpha
                ]

            // 小地图（右下）
            let minimap =
                Minimap.create (logicalW - 168.0) (logicalH - 168.0) 150.0 150.0
                    (Rect.create -ArenaRadius -ArenaRadius (ArenaRadius * 2.0) (ArenaRadius * 2.0))
                |> Minimap.withColors "rgba(10,12,28,0.7)" "#5c6bc0"
                |> Minimap.withCameraBounds false "rgba(255,255,255,0.2)"
            let blips =
                [
                    yield { WorldX = m.Player.Pos.X; WorldY = m.Player.Pos.Y; Radius = 3.0; Color = "#42a5f5" }
                    for e in m.Enemies |> Map.toSeq |> Seq.map snd do
                        yield { WorldX = e.Pos.X; WorldY = e.Pos.Y; Radius = 2.0; Color = "#ef5350" }
                ]
            let camBounds = Some (Camera2D.viewBounds m.Camera)
            let minimapOps = Minimap.toDraw camBounds blips minimap

            hudOps @ minimapOps

        // Playing：HUD 每帧变（血/计时/小地图）→ layerDirty；
        // 冻结相位：HUD 随世界一起定格，memo 以 RunId+Phase 为键，首帧后跳过构造（分层纪律第 3 条）
        let hudLayer =
            if m.Phase = Playing then
                layerDirty "hud" (buildHud ())
            else
                memoLayer "hud" (sprintf "frozen-%d-%A" m.RunId m.Phase) buildHud

        // ---------- 菜单 / 暂停 / 升级 / 结束界面 ----------
        let overlayLayers, overlayButtons =
            match m.Phase with
            | Menu ->
                // 菜单内容恒定：memo 后构造与光栅化都只发生一次（静态界面走 memoLayer，见引擎分层纪律）
                let build () =
                    [
                        yield FillRect(0.0, 0.0, logicalW, logicalH, "rgba(8,10,24,0.82)")
                        yield OutlineText("Survivor", logicalW / 2.0, 120.0,
                                          "bold 64px sans-serif", "#90caf9", "#000", "center", "top", 6.0)
                        yield FillText("WASD 移动 · 自动射击最近敌人 · 拾取经验升级",
                                       logicalW / 2.0, 220.0, "16px sans-serif", "#cfd8dc", "center", "top")
                        yield FillText(sprintf "存活 %d 秒即可通关" (int SurvivalGoal),
                                       logicalW / 2.0, 250.0, "15px sans-serif", "#b0bec5", "center", "top")
                        // 按钮
                        yield FillRoundRect(logicalW / 2.0 - 110.0, 320.0, 220.0, 56.0, 8.0, "#3949ab")
                        yield StrokeRoundRect(logicalW / 2.0 - 110.0, 320.0, 220.0, 56.0, 8.0, "#7986cb", 2.0)
                        yield OutlineText("开始游戏", logicalW / 2.0, 336.0,
                                          "bold 24px sans-serif", "#ffffff", "#000", "center", "top", 4.0)
                    ]
                let btn = { X = logicalW / 2.0 - 110.0; Y = 320.0; W = 220.0; H = 56.0; Msg = Some Start }
                [ memoLayer "menu" "menu" build ], [ btn ]

            | Paused ->
                // 暂停界面内容恒定：memo 后冻结期间不再重复构造/光栅化
                let build () =
                    [
                        yield FillRect(0.0, 0.0, logicalW, logicalH, "rgba(0,0,0,0.55)")
                        yield OutlineText("已暂停", logicalW / 2.0, 180.0,
                                          "bold 52px sans-serif", "#ffffff", "#000", "center", "top", 5.0)
                        yield FillText("按 Esc / P 继续", logicalW / 2.0, 270.0,
                                       "16px sans-serif", "#cfd8dc", "center", "top")
                        yield FillRoundRect(logicalW / 2.0 - 110.0, 320.0, 220.0, 50.0, 8.0, "#3949ab")
                        yield OutlineText("继续", logicalW / 2.0, 334.0,
                                          "bold 22px sans-serif", "#fff", "#000", "center", "top", 4.0)
                    ]
                let btn = { X = logicalW / 2.0 - 110.0; Y = 320.0; W = 220.0; H = 50.0; Msg = Some Resume }
                [ memoLayer "pause" "pause" build ], [ btn ]

            | LevelUp ->
                // 三个升级选项卡
                let cardW = 240.0
                let cardH = 200.0
                let gap = 24.0
                let totalW = cardW * 3.0 + gap * 2.0
                let startX = (logicalW - totalW) / 2.0
                let cardY = 200.0
                // 三张选项卡确定后内容冻结：version 用选项名拼出，选项不变则整层复用（含按钮坐标）
                let version = m.PendingChoices |> List.map (fun u -> u.Name) |> String.concat "|"
                let build () =
                    let ops = ResizeArray<Draw>()
                    ops.Add(FillRect(0.0, 0.0, logicalW, logicalH, "rgba(8,10,24,0.78)"))
                    ops.Add(OutlineText("升级！选择一项强化", logicalW / 2.0, 110.0,
                                        "bold 36px sans-serif", "#ffd54f", "#000", "center", "top", 5.0))
                    m.PendingChoices |> List.iteri (fun i up ->
                        let x = startX + float i * (cardW + gap)
                        ops.Add(FillRoundRect(x, cardY, cardW, cardH, 10.0, "rgba(40,48,90,0.95)"))
                        ops.Add(StrokeRoundRect(x, cardY, cardW, cardH, 10.0, "#7986cb", 2.0))
                        ops.Add(OutlineText(up.Name, x + cardW / 2.0, cardY + 28.0,
                                            "bold 20px sans-serif", "#fff", "#000", "center", "top", 3.0))
                        for (line, idx) in wrapText "14px sans-serif" (cardW - 28.0) up.Desc |> List.mapi (fun i l -> l, i) do
                            ops.Add(FillText(line, x + 14.0, cardY + 90.0 + float idx * 20.0,
                                             "14px sans-serif", "#cfd8dc", "left", "top"))
                        ops.Add(FillRoundRect(x + 20.0, cardY + cardH - 56.0, cardW - 40.0, 40.0, 6.0, "#43a047"))
                        ops.Add(OutlineText("选择", x + cardW / 2.0, cardY + cardH - 48.0,
                                            "bold 18px sans-serif", "#fff", "#000", "center", "top", 3.0)))
                    List.ofSeq ops
                // 按钮仅用于命中测试，必须每帧按当前选项重建（不参与图层缓存）
                let buttonsResizeArr = ResizeArray<ButtonDef<Msg>>()
                m.PendingChoices |> List.iteri (fun i _ ->
                    let x = startX + float i * (cardW + gap)
                    buttonsResizeArr.Add(
                        { X = x + 20.0; Y = cardY + cardH - 56.0; W = cardW - 40.0; H = 40.0
                          Msg = Some (ChooseUpgrade i) }))
                [ memoLayer "levelup" version build ], List.ofSeq buttonsResizeArr

            | GameOver ->
                // 结算内容由本局成绩决定：version 拼成绩，成绩不变则整层复用
                let build () =
                    [
                        yield FillRect(0.0, 0.0, logicalW, logicalH, "rgba(20,4,4,0.82)")
                        yield OutlineText("你阵亡了", logicalW / 2.0, 150.0,
                                          "bold 56px sans-serif", "#ef5350", "#000", "center", "top", 6.0)
                        yield FillText(sprintf "存活 %.1f 秒 · 击杀 %d" m.Time m.Kills,
                                       logicalW / 2.0, 250.0, "18px sans-serif", "#ffccbc", "center", "top")
                        yield FillText(sprintf "最佳 %.1f 秒 / %d 击杀" m.BestTime m.BestKills,
                                       logicalW / 2.0, 282.0, "15px sans-serif", "#b0bec5", "center", "top")
                        yield FillRoundRect(logicalW / 2.0 - 110.0, 340.0, 220.0, 52.0, 8.0, "#c62828")
                        yield OutlineText("再来一局", logicalW / 2.0, 354.0,
                                          "bold 22px sans-serif", "#fff", "#000", "center", "top", 4.0)
                        yield FillRoundRect(logicalW / 2.0 - 110.0, 404.0, 220.0, 42.0, 8.0, "#37474f")
                        yield OutlineText("返回菜单", logicalW / 2.0, 416.0,
                                          "bold 18px sans-serif", "#eceff1", "#000", "center", "top", 3.0)
                    ]
                let btns =
                    [ { X = logicalW / 2.0 - 110.0; Y = 340.0; W = 220.0; H = 52.0; Msg = Some Restart }
                      { X = logicalW / 2.0 - 110.0; Y = 404.0; W = 220.0; H = 42.0; Msg = Some ToMenu } ]
                [ memoLayer "gameover" (sprintf "%f-%d-%f-%d" m.Time m.Kills m.BestTime m.BestKills) build ], btns

            | Victory ->
                // 胜利结算内容由本局成绩决定：version 拼成绩，成绩不变则整层复用
                let build () =
                    [
                        yield FillRect(0.0, 0.0, logicalW, logicalH, "rgba(4,20,12,0.82)")
                        yield OutlineText("通关胜利！", logicalW / 2.0, 150.0,
                                          "bold 56px sans-serif", "#69f0ae", "#000", "center", "top", 6.0)
                        yield FillText(sprintf "存活 %.1f 秒 · 击杀 %d" m.Time m.Kills,
                                       logicalW / 2.0, 250.0, "18px sans-serif", "#c8e6c9", "center", "top")
                        yield FillText(sprintf "最佳 %.1f 秒 / %d 击杀" m.BestTime m.BestKills,
                                       logicalW / 2.0, 282.0, "15px sans-serif", "#b0bec5", "center", "top")
                        yield FillRoundRect(logicalW / 2.0 - 110.0, 340.0, 220.0, 52.0, 8.0, "#2e7d32")
                        yield OutlineText("再来一局", logicalW / 2.0, 354.0,
                                          "bold 22px sans-serif", "#fff", "#000", "center", "top", 4.0)
                        yield FillRoundRect(logicalW / 2.0 - 110.0, 404.0, 220.0, 42.0, 8.0, "#37474f")
                        yield OutlineText("返回菜单", logicalW / 2.0, 416.0,
                                          "bold 18px sans-serif", "#eceff1", "#000", "center", "top", 3.0)
                    ]
                let btns =
                    [ { X = logicalW / 2.0 - 110.0; Y = 340.0; W = 220.0; H = 52.0; Msg = Some Restart }
                      { X = logicalW / 2.0 - 110.0; Y = 404.0; W = 220.0; H = 42.0; Msg = Some ToMenu } ]
                [ memoLayer "victory" (sprintf "%f-%d-%f-%d" m.Time m.Kills m.BestTime m.BestKills) build ], btns

            | Playing ->
                // 右上提示：Esc 暂停
                let ops =
                    [ FillText("Esc 暂停", logicalW - 18.0, 60.0, "11px sans-serif",
                               "rgba(255,255,255,0.4)", "right", "top") ]
                [ layerDirty "hint" ops ], []

        let layers = [ worldLayer; hudLayer ] @ overlayLayers
        layers, overlayButtons

    {
        CanvasId = canvasId
        LogicalWidth = logicalW
        LogicalHeight = logicalH
        Background = "#07081a"
        MaxRenderScale = Some 2.0
        Init = init
        Step = step
        Update = update
        View = view
    }

// ==================== 入口 ====================

/// 启动游戏。调用前平台实现必须已经 install 到 Fable.Elmish.Canvas2DPlatform。
let run (storage: IStorage) (audio: IAudio) (canvasId: string) : unit =
    let cfg = makeConfig storage audio canvasId
    Program.mkProgram (wrapInit cfg) (wrapUpdate cfg) emptyView
    |> Program.withSubscription (subscribe cfg)
    |> withCanvas2DDiff (diffConfig cfg)
    |> Program.run
