// Hud.fs
// Game 层：常用 HUD 组件——血条、伤害飘字、小地图。
//
// 所有组件都是「纯数据 + 纯函数」：持有自身不可变状态，step 推进时间，
// toDraw 产出 DrawCmd 列表（屏幕坐标，通常在世界渲染之后、相机还原之后绘制）。
// 不直接依赖平台运行时，Canvas2D 只用于产出绘制指令。

module FabPlay.Elmish.Hud

open FabPlay.Core
open FabPlay.Core.Math

// ============================================================
// 血条（通用进度条）
// ============================================================

/// 一条水平进度条（血条/能量条/蓄力条）。
type Bar = {
    X: float
    Y: float
    Width: float
    Height: float
    /// 0..1 进度。
    Value: float
    /// 背景色（空槽）。
    BgColor: string
    /// 填充色。
    FgColor: string
    /// 边框色（空串表示不描边）。
    BorderColor: string
    /// 边框线宽。
    BorderWidth: float
    /// 圆角半径（0 为直角）。
    Radius: float
    /// 是否在低血量时变色（< 0.3 红，< 0.6 黄）。
    DangerTint: bool
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Bar =

    let create x y w h =
        { X = x; Y = y; Width = w; Height = h
          Value = 1.0; BgColor = "rgba(0,0,0,0.5)"; FgColor = "#3ad66b"
          BorderColor = "#000"; BorderWidth = 1.0; Radius = 2.0; DangerTint = false }

    let withValue v (b: Bar) = { b with Value = clamp01 v }
    let withColors bg fg (b: Bar) = { b with BgColor = bg; FgColor = fg }
    let withBorder color width (b: Bar) = { b with BorderColor = color; BorderWidth = width }
    let withRadius r (b: Bar) = { b with Radius = max 0.0 r }
    let withDangerTint enabled (b: Bar) = { b with DangerTint = enabled }

    let private dangerColor v =
        if v < 0.3 then "#e8453c"
        elif v < 0.6 then "#f0c43a"
        else "#3ad66b"

    /// 产出绘制指令（屏幕坐标）。
    let toDraw (b: Bar) =
        let fg = if b.DangerTint then dangerColor b.Value else b.FgColor
        let fillW = b.Width * b.Value
        [
            if b.Radius > 0.0 then
                yield Fable.Elmish.Canvas2D.FillRoundRect(b.X, b.Y, b.Width, b.Height, b.Radius, b.BgColor)
                if fillW > 0.0 then
                    yield Fable.Elmish.Canvas2D.FillRoundRect(b.X, b.Y, fillW, b.Height, b.Radius, fg)
            else
                yield Fable.Elmish.Canvas2D.FillRect(b.X, b.Y, b.Width, b.Height, b.BgColor)
                if fillW > 0.0 then
                    yield Fable.Elmish.Canvas2D.FillRect(b.X, b.Y, fillW, b.Height, fg)
            if b.BorderColor <> "" && b.BorderWidth > 0.0 then
                yield Fable.Elmish.Canvas2D.StrokeRect(b.X, b.Y, b.Width, b.Height, b.BorderColor, b.BorderWidth)
        ]

// ============================================================
// 伤害飘字（世界坐标，向上漂浮并淡出）
// ============================================================

/// 一条飘字实例。
[<Struct>]
type FloatText = {
    X: float
    Y: float
    Vy: float           // 每秒上浮速度（通常为负）
    Life: float
    MaxLife: float
    Text: string
    Color: string
    Font: string
    Scale0: float
    Scale1: float
}

/// 飘字系统（数组 + Count 紧凑存储，同 Particles 模式）。
type FloatTextSystem = {
    Items: FloatText[]
    Count: int
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module FloatTextSystem =

    let empty = { Items = Array.empty; Count = 0 }

    let create cap =
        { Items = Array.zeroCreate (max 4 cap); Count = 0 }

    let count (s: FloatTextSystem) = s.Count

    let private ensureCap (s: FloatTextSystem) =
        if s.Count < s.Items.Length then s
        else
            let newCap = max (s.Items.Length * 2) 8
            let arr = Array.zeroCreate newCap
            Array.blit s.Items 0 arr 0 s.Count
            { s with Items = arr }

    let spawn (text: string) (x: float) (y: float) (color: string) (font: string)
              (vy: float) (life: float) (s: FloatTextSystem) =
        let s = ensureCap s
        let item = {
            X = x; Y = y; Vy = vy; Life = max 0.01 life; MaxLife = max 0.01 life
            Text = text; Color = color; Font = font; Scale0 = 0.7; Scale1 = 1.0
        }
        s.Items.[s.Count] <- item
        { s with Count = s.Count + 1 }

    /// 自定义缩放曲线（scale0 起始，scale1 结束）。
    let spawnScaled text x y color font vy life scale0 scale1 s =
        let s = ensureCap s
        let item = {
            X = x; Y = y; Vy = vy; Life = max 0.01 life; MaxLife = max 0.01 life
            Text = text; Color = color; Font = font; Scale0 = scale0; Scale1 = scale1
        }
        s.Items.[s.Count] <- item
        { s with Count = s.Count + 1 }

    let step (dt: float) (s: FloatTextSystem) =
        if s.Count = 0 then s
        else
            let arr = Array.copy s.Items
            let mutable w = 0
            for i in 0 .. s.Count - 1 do
                let it = arr.[i]
                let life = it.Life - dt
                if life > 0.0 then
                    arr.[w] <- { it with Y = it.Y + it.Vy * dt; Life = life }
                    w <- w + 1
            { s with Items = arr; Count = w }

    /// 产出绘制指令。这些是世界坐标，需在相机变换激活时绘制；
    /// 若希望飘字不随相机缩放，可在调用前 Save + 反向 Scale + Restore。
    let toDraw (s: FloatTextSystem) =
        [
            for i in 0 .. s.Count - 1 do
                let it = s.Items.[i]
                let t = 1.0 - it.Life / it.MaxLife
                let alpha = if it.Life < it.MaxLife * 0.3 then it.Life / (it.MaxLife * 0.3) else 1.0
                let scale = it.Scale0 + (it.Scale1 - it.Scale0) * t
                let x = it.X
                let y = it.Y
                yield Fable.Elmish.Canvas2D.Save
                yield Fable.Elmish.Canvas2D.Translate(x, y)
                yield Fable.Elmish.Canvas2D.Scale(scale, scale)
                yield Fable.Elmish.Canvas2D.SetAlpha (clamp01 alpha)
                yield Fable.Elmish.Canvas2D.FillText(it.Text, 0.0, 0.0, it.Font, it.Color, "center", "middle")
                yield Fable.Elmish.Canvas2D.Restore
        ]

// ============================================================
// 小地图
// ============================================================

/// 小地图上的一个标记点（世界坐标）。
[<Struct>]
type MinimapBlip = {
    /// 世界坐标 X。
    WorldX: float
    /// 世界坐标 Y。
    WorldY: float
    /// 标记半径（屏幕像素）。
    Radius: float
    Color: string
}

/// 小地图配置与状态。
type Minimap = {
    /// 屏幕左上角 X。
    X: float
    Y: float
    Width: float
    Height: float
    /// 世界坐标范围（映射到整个小地图）。
    WorldBounds: Rect
    Background: string
    BorderColor: string
    BorderWidth: float
    /// 是否随相机视野高亮可见区域（需传入相机）。
    ShowCameraBounds: bool
    CameraBoundsColor: string
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Minimap =

    let create x y w h worldBounds =
        { X = x; Y = y; Width = w; Height = h
          WorldBounds = worldBounds
          Background = "rgba(0,0,0,0.5)"; BorderColor = "#fff"; BorderWidth = 1.0
          ShowCameraBounds = true; CameraBoundsColor = "rgba(255,255,255,0.35)" }

    let withWorldBounds bounds (m: Minimap) = { m with WorldBounds = bounds }
    let withColors bg border (m: Minimap) = { m with Background = bg; BorderColor = border }
    let withCameraBounds enabled color (m: Minimap) =
        { m with ShowCameraBounds = enabled; CameraBoundsColor = color }

    /// 世界坐标 -> 小地图屏幕坐标。
    let worldToMap (m: Minimap) (wx: float) (wy: float) : float * float =
        let sx = if m.WorldBounds.W <= 0.0 then 0.0 else (wx - m.WorldBounds.X) / m.WorldBounds.W
        let sy = if m.WorldBounds.H <= 0.0 then 0.0 else (wy - m.WorldBounds.Y) / m.WorldBounds.H
        m.X + clamp01 sx * m.Width, m.Y + clamp01 sy * m.Height

    /// 产出小地图底图 + 相机视野框 + blips 的绘制指令。
    /// cameraBounds 为当前相机可见世界 AABB（用 Camera2D.viewBounds 取得）；不需要时传 None。
    let toDraw (cameraBounds: Rect option) (blips: MinimapBlip seq) (m: Minimap) =
        [
            yield Fable.Elmish.Canvas2D.FillRect(m.X, m.Y, m.Width, m.Height, m.Background)
            match cameraBounds with
            | Some cb when m.ShowCameraBounds ->
                let x1, y1 = worldToMap m cb.X cb.Y
                let x2, y2 = worldToMap m (cb.X + cb.W) (cb.Y + cb.H)
                yield Fable.Elmish.Canvas2D.FillRect(x1, y1, max 1.0 (x2 - x1), max 1.0 (y2 - y1), m.CameraBoundsColor)
            | _ -> ()
            for b in blips do
                let mx, my = worldToMap m b.WorldX b.WorldY
                yield Fable.Elmish.Canvas2D.FillCircle(mx, my, b.Radius, b.Color)
            if m.BorderColor <> "" && m.BorderWidth > 0.0 then
                yield Fable.Elmish.Canvas2D.StrokeRect(m.X, m.Y, m.Width, m.Height, m.BorderColor, m.BorderWidth)
        ]
