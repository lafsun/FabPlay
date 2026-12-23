/// Sprite sheet（精灵图）切帧与帧动画纯函数工具。
/// 与运行时无关：只做坐标/索引计算，不接触图片对象或 Canvas，故 Web / 小游戏 / Godot 共用。
/// 输出的源矩形可直接喂给 DrawImage（注意 DrawImage 的坐标单位是像素，与 sheet 帧坐标一致）。
module Fable.Elmish.Canvas2DSprite

/// 一张规则排列的精灵图描述。
/// 整图被均匀网格切为 Cols×Rows 帧，帧索引从左到右、从上到下、从 0 开始。
/// FrameW/FrameH 为单帧像素尺寸；Margin 为整图四周边距（像素）；Spacing 为帧间距（像素）。
type SpriteSheet = {
    FrameW: float
    FrameH: float
    Cols: int
    Rows: int
    Margin: float
    Spacing: float
}

/// 规则网格精灵图的便捷构造（无边距、无间距）
let grid frameW frameH cols rows =
    { FrameW = frameW; FrameH = frameH; Cols = cols; Rows = rows; Margin = 0.0; Spacing = 0.0 }

/// 帧索引 → 源矩形（sx,sy,sw,sh），像素坐标。
/// 越界索引会被夹到有效范围，避免动画配置笔误导致绘制整张图。
let frameRect (sheet: SpriteSheet) (index: int) =
    let count = max 1 (sheet.Cols * sheet.Rows)
    let i = max 0 (min index (count - 1))
    let col = i % sheet.Cols
    let row = i / sheet.Cols
    let sx = sheet.Margin + float col * (sheet.FrameW + sheet.Spacing)
    let sy = sheet.Margin + float row * (sheet.FrameH + sheet.Spacing)
    (sx, sy, sheet.FrameW, sheet.FrameH)

/// 循环动画在播放时间 elapsed（秒）下的当前帧索引。
/// fps 为每秒帧数；frameCount 为参与循环的帧数（从 startIndex 起连续）。
let loopFrame (startIndex: int) (frameCount: int) (fps: float) (elapsed: float) =
    if frameCount <= 1 || fps <= 0.0 then startIndex
    else
        let frame = int (elapsed * fps) % frameCount
        startIndex + frame

/// 一次性动画：播放到最后一帧后停住（返回最后一帧索引）。
/// 可配合 Model 中的动画开始时间戳实现爆炸等播完即销毁的特效。
let onceFrame (startIndex: int) (frameCount: int) (fps: float) (elapsed: float) =
    if frameCount <= 1 || fps <= 0.0 then startIndex
    else startIndex + min (frameCount - 1) (int (elapsed * fps))
