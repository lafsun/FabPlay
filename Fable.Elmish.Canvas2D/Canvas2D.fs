module Fable.Elmish.Canvas2D

open System
open Fable.Core
open Fable.Core.JsInterop
open Elmish
// 仅为 CanvasRenderingContext2D 的类型名；Fable 编译后类型标注被完全擦除，不产生 DOM 依赖。
open Browser.Types
open Fable.Elmish.Canvas2DPlatform
module Diag = Fable.Elmish.Canvas2DDiagnostics

// ==================== Type Extension ====================
// Fable.Browser.Dom 2.0.0 lacks ellipse; add it via Emit.

type CanvasRenderingContext2D with
    [<Emit("$0.ellipse($1,$2,$3,$4,$5,$6,$7)")>]
    member this.ellipse(x: float, y: float, rx: float, ry: float, rotation: float, startAngle: float, endAngle: float) = ()
    [<Emit("$0.setLineDash($1)")>]
    member this.setLineDash(segments: float array) = ()

// ==================== Core Types ====================

/// Canvas 视口变换：逻辑坐标 → Canvas 像素坐标
type ViewTransform = {
    Scale: float
    OffsetX: float
    OffsetY: float
    ViewW: float
    ViewH: float
}

/// 可点击按钮区域（由 Render 回调返回，用于命中检测）
type ButtonDef<'msg> = {
    X: float
    Y: float
    W: float
    H: float
    Msg: 'msg option
}

/// Canvas2D 订阅派发的消息。
/// 触摸事件统一映射为 Mouse* 消息，应用层无需区分指针类型。
/// 按钮点击不在此处出现：由 withCanvas2DDiff 用强类型按钮列表直接派发绑定的消息。
type Canvas2DMsg =
    /// 一帧推进。delta=秒；gamepads=本帧轮询到的手柄快照（不支持平台为空数组）。
    | Tick of delta: float * gamepads: RawGamepad array
    | KeyDown of string
    | KeyUp of string
    | MouseMove of float * float
    | MouseDown of float * float
    | MouseUp of float * float
    /// 多点触控（逻辑坐标）。首点同时也会产生 Mouse* 消息以兼容单指针逻辑。
    | TouchStart of id: float * x: float * y: float
    | TouchMove of id: float * x: float * y: float
    | TouchEnd of id: float * x: float * y: float
    | TouchCancel of id: float * x: float * y: float

// ============================================================
// DSL Types — 声明式 Canvas 2D 场景描述
// ============================================================

/// 路径段（用于构建自定义形状）
type PathSegment =
    | MoveTo of x: float * y: float
    | LineTo of x: float * y: float
    | Arc of x: float * y: float * r: float * startAngle: float * endAngle: float
    | Ellipse of x: float * y: float * rx: float * ry: float * rotation: float * startAngle: float * endAngle: float
    | QuadraticCurveTo of cpx: float * cpy: float * x: float * y: float
    /// 三次贝塞尔曲线：(c1x,c1y)/(c2x,c2y) 为两个控制点，(x,y) 为终点
    | BezierCurveTo of c1x: float * c1y: float * c2x: float * c2y: float * x: float * y: float
    | ClosePath

/// 渐变色描述（不可变，可比较 — 作为 Draw 的数据，不直接持有 CanvasGradient 对象）。
/// stops 为 (位置 0..1, CSS 颜色) 序列，按位置升序。
type Gradient =
    /// 线性渐变，从 (x0,y0) 到 (x1,y1)。
    | Linear of x0: float * y0: float * x1: float * y1: float * stops: (float * string) list
    /// 径向渐变，内圆 (x0,y0,r0) 到外圆 (x1,y1,r1)。
    | Radial of x0: float * y0: float * r0: float * x1: float * y1: float * r1: float * stops: (float * string) list

/// 单个绘制操作（不可变、可比较 — diff 的基础）
type Draw =
    | FillRect of x: float * y: float * w: float * h: float * color: string
    | StrokeRect of x: float * y: float * w: float * h: float * color: string * lineWidth: float
    | FillCircle of x: float * y: float * r: float * color: string
    /// 带透明度的圆：等价于 SetAlpha + FillCircle + ResetAlpha，但只占一个 op
    | FillCircleA of x: float * y: float * r: float * color: string * alpha: float
    /// 用渐变填充矩形。
    | FillRectGradient of x: float * y: float * w: float * h: float * gradient: Gradient
    /// 用渐变填充圆。
    | FillCircleGradient of x: float * y: float * r: float * gradient: Gradient
    /// 用渐变填充圆角矩形。
    | FillRoundRectGradient of x: float * y: float * w: float * h: float * radius: float * gradient: Gradient
    /// 用渐变描边矩形（lineWidth 以逻辑坐标计）
    | StrokeRectGradient of x: float * y: float * w: float * h: float * lineWidth: float * gradient: Gradient
    /// 用渐变描边圆
    | StrokeCircleGradient of x: float * y: float * r: float * lineWidth: float * gradient: Gradient
    /// 用渐变描边圆角矩形
    | StrokeRoundRectGradient of x: float * y: float * w: float * h: float * radius: float * lineWidth: float * gradient: Gradient
    | FillEllipse of x: float * y: float * rx: float * ry: float * rotation: float * color: string
    /// 描边椭圆（椭圆轮廓，线宽以逻辑坐标计）
    | StrokeEllipse of x: float * y: float * rx: float * ry: float * rotation: float * color: string * lineWidth: float
    /// 描边圆（线宽以逻辑坐标计，受当前变换影响）
    | StrokeCircle of x: float * y: float * r: float * color: string * lineWidth: float
    | FillText of text: string * x: float * y: float * font: string * color: string * align: string * baseline: string
    /// 描边文本（用当前 strokeStyle/lineWidth 勾勒文字轮廓，常用于带描边的 UI 文字）
    | StrokeText of text: string * x: float * y: float * font: string * color: string * align: string * baseline: string * lineWidth: float
    /// 描边后填充文本：先描边再填充，一次调用实现带描边的实心文字（比两条 op 顺序更直观）
    | OutlineText of text: string * x: float * y: float * font: string * fill: string * stroke: string * align: string * baseline: string * lineWidth: float
    | FillRoundRect of x: float * y: float * w: float * h: float * r: float * color: string
    | StrokeRoundRect of x: float * y: float * w: float * h: float * r: float * color: string * lineWidth: float
    | FillPath of fill: string * segments: PathSegment list
    | StrokePath of color: string * lineWidth: float * segments: PathSegment list
    /// 绘制一张已注册的图片（按 imageKey 从资源注册表查找）。
    /// src 为精灵图上的源矩形（sx,sy,sw,sh，像素坐标），用于 sprite sheet 切帧；
    /// dst 为逻辑坐标目标矩形（dx,dy,dw,dh）；rotation 绕目标中心旋转（弧度）；
    /// alpha 为附加透明度（与图层 alpha 相乘）。图片尚未加载时该 op 被跳过。
    | DrawImage of imageKey: string * src: (float * float * float * float) * dst: (float * float * float * float) * rotation: float * alpha: float
    /// 带 pivot 与翻转的精灵绘制。
    /// position 为锚点在逻辑坐标中的位置；pivot 为相对精灵左上角的锚点（像素，如 (w/2,h/2) 表示中心）；
    /// scale 为尺寸缩放；flipX/flipY 水平/垂直翻转；rotation 绕锚点旋转（弧度，顺时针）。
    /// 图片未加载时该 op 被跳过。
    | DrawSprite of imageKey: string * src: (float * float * float * float) * position: (float * float) * pivot: (float * float) * scale: (float * float) * rotation: float * flipX: bool * flipY: bool * alpha: float
    /// 9-slice（九宫格）拉伸绘制。
    /// 源图四周的固定边（left/top/right/bottom，像素）不被拉伸，中间区域按目标尺寸拉伸。
    /// 常用于 UI 面板/按钮/对话框边框。图片未加载时该 op 被跳过。
    | DrawImage9 of imageKey: string * left: float * top: float * right: float * bottom: float * dst: (float * float * float * float) * alpha: float
    /// 染色绘制图片：在目标矩形正常绘制图片后，以 source-atop 叠加一层纯色，
    /// 仅着色图片的不透明像素（用于黑白/灰度精灵换色，如玩家受击闪红、道具稀有度染色）。
    /// 该 op 会自行保存/恢复 ctx 状态与合成模式，不影响后续绘制。图片未加载时跳过。
    | TintImage of imageKey: string * src: (float * float * float * float) * dst: (float * float * float * float) * rotation: float * alpha: float * tint: string
    | SetAlpha of alpha: float
    | ResetAlpha
    /// 设置虚线样式（实线/空段交替的长度序列，如 [|5.0; 3.0|]；传空数组恢复实线）。
    /// 影响其后所有描边类图元；应在 Save/Restore 之间使用以避免泄漏到后续图层。
    | SetLineDash of segments: float array
    /// 设置阴影：颜色（CSS）、模糊半径、x/y 偏移。影响其后所有绘制；应在 Save/Restore 之间使用。
    | SetShadow of color: string * blur: float * offsetX: float * offsetY: float
    /// 关闭阴影（把 blur 置 0）。
    | ResetShadow
    /// 设置合成模式（globalCompositeOperation，如 "lighter" 用于加法发光、"multiply" 等）。
    | SetComposite of composite: string
    /// 恢复合成模式为默认 "source-over"。
    | ResetComposite
    // --- 变换栈 / 裁剪 ---
    // 用于对一组图元整体做平移、旋转、缩放或裁剪（镜头推拉摇移、转场遮罩等）。
    // 必须成对使用：Save 压栈，Restore 弹栈；中间的 Translate/Rotate/Scale/Clip*
    // 只影响其后到配对 Restore 为止的绘制。Clip 采用 Canvas 默认的 nonzero 规则，
    // 与当前变换叠加。
    /// 保存当前 ctx 状态（变换、alpha、裁剪区等）到栈
    | Save
    /// 恢复到上一次 Save 时的 ctx 状态
    | Restore
    /// 平移坐标系（dx, dy）
    | Translate of dx: float * dy: float
    /// 旋转坐标系（弧度，顺时针）
    | Rotate of angle: float
    /// 缩放坐标系（sx, sy）
    | Scale of sx: float * sy: float
    /// 用矩形 (x,y,w,h) 建立裁剪区（与当前裁剪区求交）
    | ClipRect of x: float * y: float * w: float * h: float
    /// 用圆角矩形建立裁剪区（与当前裁剪区求交），常用于裁切出圆角头像/面板内容
    | ClipRoundRect of x: float * y: float * w: float * h: float * r: float
    /// 用自定义路径建立裁剪区（与当前裁剪区求交）
    | ClipPath of segments: PathSegment list

/// 图层：一组绘制操作 + 变换/裁剪/透明度，带 key 用于 diff 和离屏缓存
type Layer = {
    key: string
    translate: (float * float) option
    scale: (float * float) option
    clip: (float * float * float * float) option
    alpha: float option
    alwaysRedraw: bool       // true = 不走离屏缓存，每帧直接画进主画布（动态层用）
    /// 廉价 diff 键：Some v 时只比较 v，跳过 ops 的结构深比较。
    /// 注意：此时 translate / scale / clip 的变化不会被检测到，需一并体现在 version 中。
    version: string option
    /// 离屏缓存区域（逻辑坐标 x,y,w,h）；None = 整个逻辑视口。
    /// 收窄到实际绘制区域可大幅减少离屏画布内存与每帧清屏像素数。
    bounds: (float * float * float * float) option
    /// 本层是否用不透明像素铺满自己的 bounds。
    /// 若某个这样的层覆盖了整个逻辑视口，引擎就无需再每帧填一遍全屏背景 ——
    /// 那次填充会被该层的 blit 完全盖掉，纯属白烧填充带宽。引擎无法从 ops 推断
    /// 这一点（ops 可能只画了几个图形），故必须由调用方声明。
    opaque: bool
    ops: Draw list
}

/// 场景：全局变换 + 背景 + 图层列表
type Scene = {
    transform: ViewTransform
    background: string
    layers: Layer list
}

// ============================================================
// Helpers
// ============================================================

/// 浏览器鼠标坐标（Canvas 像素）→ 逻辑坐标
let screenToLogical (t: ViewTransform) (sx: float) (sy: float) =
    (sx - t.OffsetX) / t.Scale, (sy - t.OffsetY) / t.Scale

// ============================================================
// DSL Helpers — 构造函数
// ============================================================

// --- 基本图元 ---
let fillRect x y w h color = FillRect(x, y, w, h, color)
let strokeRect x y w h color lw = StrokeRect(x, y, w, h, color, lw)
let fillCircle x y r color = FillCircle(x, y, r, color)
let fillCircleA x y r color alpha = FillCircleA(x, y, r, color, alpha)
let fillEllipse x y rx ry rot color = FillEllipse(x, y, rx, ry, rot, color)
let strokeEllipse x y rx ry rot color lw = StrokeEllipse(x, y, rx, ry, rot, color, lw)
let strokeCircle x y r color lw = StrokeCircle(x, y, r, color, lw)

// --- 渐变 ---
/// 线性渐变描述：从 (x0,y0) 到 (x1,y1)，stops 为 (0..1 位置, 颜色)。
let linearGradient x0 y0 x1 y1 stops = Linear(x0, y0, x1, y1, stops)
/// 径向渐变描述：内圆 (x0,y0,r0) 到外圆 (x1,y1,r1)。
let radialGradient x0 y0 r0 x1 y1 r1 stops = Radial(x0, y0, r0, x1, y1, r1, stops)
let fillRectGradient x y w h gradient = FillRectGradient(x, y, w, h, gradient)
let fillCircleGradient x y r gradient = FillCircleGradient(x, y, r, gradient)
let fillRoundRectGradient x y w h r gradient = FillRoundRectGradient(x, y, w, h, r, gradient)
let strokeRectGradient x y w h lw gradient = StrokeRectGradient(x, y, w, h, lw, gradient)
let strokeCircleGradient x y r lw gradient = StrokeCircleGradient(x, y, r, lw, gradient)
let strokeRoundRectGradient x y w h r lw gradient = StrokeRoundRectGradient(x, y, w, h, r, lw, gradient)

// --- 阴影 / 合成 ---
/// 设置阴影（颜色、模糊半径、x/y 偏移）。应在 Save/Restore 之间使用。
let setShadow color blur offsetX offsetY = SetShadow(color, blur, offsetX, offsetY)
let resetShadow = ResetShadow
/// 设置 globalCompositeOperation（如 "lighter" 加法发光、"multiply"）。
let setComposite composite = SetComposite composite
let resetComposite = ResetComposite
/// 设置虚线样式（传空数组恢复实线）
let setLineDash segments = SetLineDash segments
let fillText text x y font color = FillText(text, x, y, font, color, "left", "alphabetic")
let fillTextCenter text x y font color = FillText(text, x, y, font, color, "center", "top")
let fillTextWith text x y font color align baseline = FillText(text, x, y, font, color, align, baseline)
let strokeText text x y font color lw = StrokeText(text, x, y, font, color, "left", "alphabetic", lw)
let strokeTextWith text x y font color align baseline lw = StrokeText(text, x, y, font, color, align, baseline, lw)
/// 带描边的实心文字（先描边后填充），align 默认居中、baseline 默认 top
let outlineText text x y font fillColor strokeColor lw =
    OutlineText(text, x, y, font, fillColor, strokeColor, "center", "top", lw)
let outlineTextWith text x y font fillColor strokeColor align baseline lw =
    OutlineText(text, x, y, font, fillColor, strokeColor, align, baseline, lw)
let fillRoundRect x y w h r color = FillRoundRect(x, y, w, h, r, color)
let strokeRoundRect x y w h r color lw = StrokeRoundRect(x, y, w, h, r, color, lw)
let fillPath color segments = FillPath(color, segments)
let strokePath color lw segments = StrokePath(color, lw, segments)
let setAlpha a = SetAlpha a
let resetAlpha = ResetAlpha

// --- 变换栈 / 裁剪 ---
// 成对使用：[ save; translate ...; ...图元...; restore ]。
let save = Save
let restore = Restore
let translate dx dy = Translate(dx, dy)
let rotate angle = Rotate angle
let scale sx sy = Scale(sx, sy)
let clipRect x y w h = ClipRect(x, y, w, h)
/// 用圆角矩形建立裁剪区（需在 Save/Restore 之间使用）
let clipRoundRect x y w h r = ClipRoundRect(x, y, w, h, r)
let clipPath segments = ClipPath segments

/// 便捷包装：把一组 ops 包在 Save / Restore 之间，
/// 并在内部先应用给定的平移（可选旋转/缩放）。典型用法：
///   around 100.0 100.0 (rotate 0.5) [ fillRect -10 -10 20 20 "red" ]
/// 会让矩形绕 (100,100) 旋转。transformOps 为空时仅做平移。
let around (cx: float) (cy: float) (transformOps: Draw list) (body: Draw list) : Draw list =
    [ yield Save
      yield Translate(cx, cy)
      yield! transformOps
      yield! body
      yield Restore ]

// --- 图片 / 精灵 ---
/// 绘制已注册图片的指定源矩形到目标矩形（无旋转、不透明）
let drawImage imageKey (sx, sy, sw, sh) (dx, dy, dw, dh) =
    DrawImage(imageKey, (sx, sy, sw, sh), (dx, dy, dw, dh), 0.0, 1.0)
/// 绘制整张图片到目标矩形（无旋转、不透明）
let drawImageFull imageKey (dx, dy, dw, dh) =
    DrawImage(imageKey, (0.0, 0.0, 0.0, 0.0), (dx, dy, dw, dh), 0.0, 1.0)
/// 绘制整张图片并附加旋转（弧度，绕目标中心）与透明度
let drawImageEx imageKey (dx, dy, dw, dh) rotation alpha =
    DrawImage(imageKey, (0.0, 0.0, 0.0, 0.0), (dx, dy, dw, dh), rotation, alpha)

/// 带 pivot/翻转的精灵：以 (px, py) 为锚点（相对精灵左上角）定位到 (x, y)，
/// 可缩放、绕锚点旋转、水平/垂直翻转。src 为源矩形（sw<=0 表示整张图）。
let drawSprite imageKey (sx, sy, sw, sh) (x, y) (px, py) (scaleX, scaleY) rotation flipX flipY alpha =
    DrawSprite(imageKey, (sx, sy, sw, sh), (x, y), (px, py), (scaleX, scaleY), rotation, flipX, flipY, alpha)

/// 9-slice 九宫格拉伸。四边边宽（left/top/right/bottom，像素）保持不拉伸。
let drawImage9 imageKey left top right bottom (dx, dy, dw, dh) alpha =
    DrawImage9(imageKey, left, top, right, bottom, (dx, dy, dw, dh), alpha)

/// 染色绘制：正常绘制图片后叠加一层 tint 纯色（仅着色不透明像素）。
/// src 为源矩形（sw<=0 表示整张图），可绕目标中心旋转。
let tintImage imageKey (sx, sy, sw, sh) (dx, dy, dw, dh) rotation alpha tint =
    TintImage(imageKey, (sx, sy, sw, sh), (dx, dy, dw, dh), rotation, alpha, tint)
/// 染色绘制整张图（无旋转）
let tintImageFull imageKey (dx, dy, dw, dh) tint =
    TintImage(imageKey, (0.0, 0.0, 0.0, 0.0), (dx, dy, dw, dh), 0.0, 1.0, tint)

// --- 路径段 ---
let moveTo x y = MoveTo(x, y)
let lineTo x y = LineTo(x, y)
let arc x y r sa ea = Arc(x, y, r, sa, ea)
let ellipseSeg x y rx ry rot sa ea = Ellipse(x, y, rx, ry, rot, sa, ea)
let quadraticCurveTo cpx cpy x y = QuadraticCurveTo(cpx, cpy, x, y)
let bezierCurveTo c1x c1y c2x c2y x y = BezierCurveTo(c1x, c1y, c2x, c2y, x, y)
let closePath = ClosePath

// --- 图层/场景构造 ---
//
// ===== 分层纪律（所有 Canvas2D / FabPlay 游戏都应遵守）=====
// 每帧渲染成本分两层：① View 里构造 Draw list（CPU 分配）② 光栅化（GPU 像素填充）。
//   - layerDirty：alwaysRedraw。不缓存，每帧直接画进主画布。适合“每帧都变”的内容
//     （实体、粒子、飘字、滚动地图）。静态内容用它会白白丢掉离屏缓存。
//   - layer / layerVersioned：静态层。光栅化一次进离屏画布，内容没变就只做一次 GPU blit，
//     省掉光栅化（成本②）。适合“只在离散事件才变”的内容（HUD 背板、菜单、暂停、结算、弹窗）。
//   - memoLayer：在 layerVersioned 之上再省掉 Draw list 构造（成本①）。version 不变时
//     连 build 都不调用，直接复用上次的 Layer（含 ops 与离屏像素）。适合显示期间完全静态的界面。
// 选择规则：
//   1) 每帧都动的实体/粒子/飘字       → layerDirty
//   2) 偶尔变化的背板/界面（HUD、弹窗）→ memoLayer（version 用它依赖的离散状态拼字符串）
//   3) 被近不透明全屏层完全盖住 / 玩法冻结时（暂停/升级/结算/菜单）
//     → 游戏侧按相位 gate：动态层仍用 layerDirty，冻结时改用 memoLayer，并把整个世界/HUD 的
//       Draw list 构造包进 build 惰性函数（version 用“局数 id + 相位”）。这样进入冻结相位的
//       首帧把定格画面光栅化一次，之后连构造都跳过；恢复玩法时切回 layerDirty 即每帧重画。
//       注意 version 要带“局数 id”，避免重开新局后误用上一局的冻结画面。
// 两个易错点：
//   * 不要用“每帧变化的值”（时间、计时、动画进度）当静态层的 version，否则缓存永不命中，
//     反而白加一次离屏 clear+blit。
//   * version 必须覆盖该层所有影响画面的状态，漏拼会导致该层显示过期内容。
let layer key ops = { key = key; translate = None; scale = None; clip = None; alpha = None; alwaysRedraw = false; version = None; bounds = None; opaque = false; ops = ops }

/// 动态层：不走离屏缓存，每帧直接绘制到主画布（用于水果/粒子等高速变化内容）
let layerDirty key ops = { key = key; translate = None; scale = None; clip = None; alpha = None; alwaysRedraw = true; version = None; bounds = None; opaque = false; ops = ops }

/// 带版本号的静态层：diff 只比较 version 字符串，跳过 ops 结构深比较
let layerVersioned key version ops =
    { key = key; translate = None; scale = None; clip = None; alpha = None; alwaysRedraw = false; version = Some version; bounds = None; opaque = false; ops = ops }

// memoLayer 的构造缓存：key -> (version, Layer)。
// 只持有 draw list（含图片引用），不持有离屏像素；离屏纹理仍由渲染端 _layerCache 管理，
// 场景切换会清理不活跃纹理。跨场景保留此 map 无副作用，且重进同一界面可零构造复用。
let mutable private _memoLayerCache : Map<string, string * Layer> = Map.empty

/// <summary>
/// 记忆化（memo）静态层：FabPlay 中对应 React “lazyView” 的能力。
/// 同一 key 下 version 不变时，完全不调用 build，直接复用上次返回的 Layer
/// （Draw list 与离屏像素都复用），从而连“构造 Draw list”这一层 CPU 成本也省掉；
/// version 变化时才重新调用 build。
///
/// 适合“显示期间完全静态、只在离散事件才变”的界面：菜单、暂停、升级卡、结算、HUD 背板。
/// 不要用于每帧都变的内容（实体/粒子/飘字）——那种内容 version 每帧都变，应使用 layerDirty。
/// </summary>
/// <param name="key">层的稳定标识（同一逻辑层跨帧保持不变，对应 Layer.key）。</param>
/// <param name="version">影响本层画面的状态拼出的廉价字符串（O(1)，如相位/关卡/击杀数）；不要放每帧变化的值。</param>
/// <param name="build">version 变化时才调用的构造函数，返回该层的 Draw list。</param>
let memoLayer key version (build: unit -> Draw list) : Layer =
    match Map.tryFind key _memoLayerCache with
    | Some (v, l) when v = version -> l
    | _ ->
        let l = layerVersioned key version (build ())
        _memoLayerCache <- Map.add key (version, l) _memoLayerCache
        l

let scene transform background layers =
    { transform = transform; background = background; layers = layers }

// ============================================================
// Internal State
// ============================================================

/// 当前平台实现：未注入时回退到核心包内置的浏览器实现。
let inline private plat () =
    match tryCurrent () with
    | Some p -> p
    | None -> Fable.Elmish.Canvas2DBrowser.instance

// ============================================================
// 图片资源注册表
// ============================================================
//
// DrawImage 只携带 imageKey（字符串），实际 IImage 句柄由资源加载器在此注册。
// 这样 Draw 仍是纯数据、可比较，可参与离屏缓存的结构 diff；句柄本身（含 DOM 对象）
// 不进入不可变场景描述，避免污染相等性比较。

let mutable private _images: Map<string, IImage> = Map.empty

/// 注册一张已创建（可能仍在加载）的图片。加载完成后无需重复注册 —— 同一 IImage 句柄
/// 的 IsLoaded 会自行变为 true，渲染器每帧现读。
let registerImage key (image: IImage) = _images <- _images.Add(key, image)

/// 取消注册（切换场景 / 释放资源时用）
let unregisterImage key = _images <- _images.Remove key

/// 清空全部已注册图片
let clearImages () = _images <- Map.empty

/// 按 key 取已注册图片（未注册返回 None）
let tryGetImage key = Map.tryFind key _images

/// 主画布状态：画布句柄、2D 上下文、视口集中在一处，
/// 由 ensureSurface 惰性初始化，渲染与输入订阅共用同一份缓存。
/// DPR 不缓存 —— 平台实现保证是廉价读取，每帧现取以免缩放后失配。
type private Surface = {
    Canvas: IPlatformCanvas
    Ctx: CanvasRenderingContext2D
    mutable Left: float
    mutable Top: float
    mutable CssW: float
    mutable CssH: float
}

let mutable private _surface: Surface option = None

/// 按渲染分辨率策略求本帧应使用的 dpr。
/// maxRenderScale 约束的是**有效缩放** dpr × letterbox 缩放：高 dpr 屏 + 全屏画布会让物理像素数暴涨
/// （如 dpr=2 且窄边放大 4.5 倍 → 每帧上千万像素），而纯色块 / 圆形 / 文字这类画风
/// 在 2 倍以上已看不出差别，超出部分只是白烧填充带宽，故按比例回退 dpr。
/// 回退有两道护栏：不低于 1.0（backing store 不小于 CSS 尺寸，否则整幅画面被拉伸放大而发虚），
/// 也不高于设备 dpr（高于只是插值放大，白烧带宽换不到细节）。
let private resolveDpr (maxRenderScale: float option) (viewScale: float) : float =
    let raw = (plat ()).Dpr
    match maxRenderScale with
    | Some maxScale when viewScale > 0.0 -> min raw (max 1.0 (maxScale / viewScale))
    | _ -> raw

/// 获取主画布状态（惰性创建 + 每次同步视口）。
/// 视口的失效与缓存由平台实现负责，此处只做透传。
let private ensureSurface (canvasId: string) : Surface option =
    let p = plat ()
    let surface =
        match _surface with
        | Some _ -> _surface
        | None ->
            match p.TryGetMain canvasId with
            | None -> None
            | Some canvas ->
                _surface <-
                    Some
                        { Canvas = canvas
                          Ctx = canvas.Context
                          Left = 0.0; Top = 0.0; CssW = 0.0; CssH = 0.0 }
                _surface
    match surface, p.TryGetViewport() with
    | Some s, Some v ->
        s.Left <- v.Left
        s.Top <- v.Top
        s.CssW <- v.CssW
        s.CssH <- v.CssH
    | _ -> ()
    surface

let mutable private _lastTransform: ViewTransform option = None

// Offscreen canvas cache state
type private CacheEntry = {
    Canvas: IPlatformCanvas
    Ctx: CanvasRenderingContext2D
    Layer: Layer        // 上次渲染的 Layer（用于结构性比较 / version 比较）
    BoundsX: float      // 缓存区域左上角（逻辑坐标）
    BoundsY: float
    BoundsW: float      // 缓存区域尺寸（逻辑坐标）
    BoundsH: float
    PhysW: int          // 离屏画布物理宽度 = BoundsW * Scale * dpr
    PhysH: int          // 离屏画布物理高度 = BoundsH * Scale * dpr
}
let mutable private _layerCache: Map<string, CacheEntry> = Map.empty
let mutable private _prevTransform: ViewTransform option = None

/// 主画布 backing store 刚被重写过（该操作会把画布清空）。
/// 跳过全屏背景填充时，letterbox 黑边必须在此之后补画一次，否则会残留透明区域。
let mutable private _canvasCleared = true

/// 诊断用：最近一次 Tick 派发的时刻，用于量测 tick → 实际渲染之间的延迟
let mutable private _lastTickAt = 0.0

/// 诊断用：上一帧的已用堆，用于在长帧现场判断是否刚发生过 GC（堆突降）
let mutable private _lastHeap = 0.0

/// 重置与画布生命周期绑定的全部模块级渲染状态。
/// 宿主画布被销毁（如 Web 壳移除 iframe 后重新挂载、得到一个全新的 canvas 元素）后必须调用，
/// 否则引擎会复用指向已分离 canvas 的缓存 surface / layer / transform，导致画面画到失效画布上而新画布黑屏。
/// 不清理已注册位图与测量上下文：它们不依赖宿主主画布，可跨实例复用。
let resetRuntimeState () =
    _surface <- None
    _layerCache <- Map.empty
    _memoLayerCache <- Map.empty
    _lastTransform <- None
    _prevTransform <- None
    _canvasCleared <- true
    // 同步释放平台层缓存的主画布句柄（浏览器实现缓存了 getElementById 结果）
    match tryCurrent () with
    | Some p -> p.ResetMainCanvas ()
    | None -> Fable.Elmish.Canvas2DBrowser.resetMainCanvas ()

// ============================================================
// Subscriptions
// ============================================================

/// 标准 Canvas2D 订阅：平台帧回调 Tick + 归一化输入（键盘 / 指针）
let subscriptions (canvasId: string) : Sub<Canvas2DMsg> =
    // Tick: 平台帧循环
    let tickSub (dispatch: Dispatch<Canvas2DMsg>) : IDisposable =
        let p = plat ()
        let mutable lastTime: float option = None
        let mutable alive = true
        // 时间借还：一次掉帧让原始间隔翻倍，若直接交给变步长积分，所有物体的位移会在同一帧 ×2 —— 
        // 这就是肉眼看到的「全体一起跳一下」。故长帧多出的时间不一次性发放，记为欠账分摊到后续几帧
        // 偿还：总时间守恒，只是到账晚几十毫秒（不可辨），换来位移增量连续。
        let mutable nominal = 0.0   // 标称帧长（秒）= 屏幕刷新周期的估计值
        let mutable debt = 0.0      // 尚未发放的时间（秒）
        let mutable outlierRun = 0  // 连续「远超标称帧长」的帧数，用于区分偶发掉帧与刷新率真的变了
        let hardCap = 1.0 / 30.0    // 原始间隔上限：切后台回来时避免把几秒钟一次性算进物理
        let burst = 1.12            // 单帧最多发放标称帧长的多少倍，决定偿还速度与可见跳变上限
        let debtCap = 3.0           // 欠账上限 = nominal * 此值，超出直接丢弃（宁可慢一点也不疯狂追赶）
        let rec loop (time: float) =
            if alive then
                match lastTime with
                | None -> lastTime <- Some time
                | Some last ->
                    let raw = time - last
                    lastTime <- Some time
                    let capped = min (raw / 1000.0) hardCap
                    // 配额必须用「本帧之前」的标称帧长来算：若先把当前帧混进 nominal 再乘 burst，
                    // 长帧就抬高了自己的闸门，跳变会突破 burst 上限。
                    let quota = if nominal <= 0.0 then capped else nominal * burst
                    // nominal 要估计的是屏幕刷新周期，而掉帧只会让间隔变成刷新周期的整数倍 ——
                    // 它携带的是「丢了几帧」而非「刷新率变了」。让长帧参与平均，就等于让一串掉帧
                    // 把配额一路推高（实测 16.7 → 18.2，配额 18.7 → 20.4，跳变达 21%），故整体排除。
                    // 但低端机真的稳定在 30fps 时 nominal 必须跟上，否则配额永远追不上真实时间，
                    // 欠账触顶后被丢弃 —— 画面会永久慢放。区分二者只能靠持续性：偶发掉帧是零星的，
                    // 刷新率变化是连续的。（这一点靠调平滑系数做不到：要让 4 帧风暴移动不足 2%，
                    // 就得让持续变化收敛慢到十几秒，两个目标互斥。）
                    if nominal <= 0.0 then nominal <- capped
                    elif capped <= nominal * 1.5 then
                        outlierRun <- 0
                        nominal <- nominal * 0.9 + capped * 0.1
                    else
                        outlierRun <- outlierRun + 1
                        if outlierRun >= 10 then nominal <- nominal * 0.9 + capped * 0.1
                    let budget = capped + debt
                    let delta = min budget quota
                    debt <- min (budget - delta) (nominal * debtCap)
                    // --- 诊断埋点（默认关闭）---
                    Diag.bump "frames"
                    Diag.sample "interval" raw
                    Diag.sample "deltaMs" (delta * 1000.0)
                    Diag.sample "debtMs" (debt * 1000.0)
                    if debt > 0.0005 then Diag.bump "smoothing"
                    if raw / 1000.0 > 1.0 / 30.0 then Diag.bump "clamped(>33ms)"
                    // 切后台 / 断点暂停会产生几百毫秒以上的间隔，与真正的掉帧是两回事。
                    // 混在一起计数会污染 longFrame，压测时就分不清压力是否真的造成了掉帧。
                    if raw > 200.0 then Diag.bump "suspend(>200ms)"
                    elif raw > 20.0 then
                        Diag.bump "longFrame(>20ms)"
                        // 长帧极罕见却足以造成一次全体可见跳动，且会被环形缓冲挤出统计，
                        // 故在此固定现场：上一帧引擎自身耗时（ops/draw）与堆变化，
                        // 用以区分「引擎画得慢」与「宿主外因（GC / 合成 / 其它线程）」。
                        if Diag.enabled then
                            let heap = Diag.heapUsed ()
                            let heapDelta = heap - _lastHeap
                            Diag.logEvent (
                                sprintf
                                    "长帧 interval=%.1fms 发放=%.1fms 欠账=%.1fms 上一帧 ops=%.2f draw=%.2f 堆=%.2fMB Δ堆=%+.2fMB%s"
                                    raw (delta * 1000.0) (debt * 1000.0)
                                    (Diag.lastOf "opsMs") (Diag.lastOf "drawMs")
                                    (heap / 1048576.0) (heapDelta / 1048576.0)
                                    (if heapDelta < 0.0 then " ←堆下降,疑似GC" else ""))
                    if Diag.enabled then
                        Diag.sample "heapMB" (Diag.heapUsed () / 1048576.0)
                        _lastHeap <- Diag.heapUsed ()

                    _lastTickAt <- Diag.now ()
                    // --------------------------
                    dispatch (Tick(delta, p.PollGamepads()))
                p.RequestFrame loop
        p.RequestFrame loop
        { new IDisposable with member _.Dispose() = alive <- false }

    // 输入：平台已把鼠标 / 触摸归一化为 RawInput，此处只做消息映射
    let inputSub (dispatch: Dispatch<Canvas2DMsg>) : IDisposable =
        // 空格滚动页面、Esc 退出全屏、F3 触发浏览器功能，游戏内一律拦截；
        // Ctrl / Cmd 组合键（Ctrl+S、Ctrl+I 等）全部放行给宿主
        let isPreventKey (key: string) (modified: bool) =
            match key with
            | _ when modified -> false
            | "F3" | "Escape" | " " -> true
            | _ -> false
        let onInput input =
            // CSS 像素坐标 -> 当前帧逻辑坐标（变换尚未就绪时丢弃该触控事件）
            let toLogical x y =
                _lastTransform |> Option.map (fun t -> screenToLogical t x y)
            match input with
            | RawKeyDown(key, modified, preventDefault) ->
                dispatch (KeyDown key)
                if isPreventKey key modified then preventDefault ()
            | RawKeyUp key -> dispatch (KeyUp key)
            | RawPointerMove(x, y) -> dispatch (MouseMove(x, y))
            | RawPointerDown(x, y) -> dispatch (MouseDown(x, y))
            | RawPointerUp(x, y) -> dispatch (MouseUp(x, y))
            | RawTouchStart(id, x, y) ->
                toLogical x y |> Option.iter (fun (lx, ly) -> dispatch (TouchStart(id, lx, ly)))
            | RawTouchMove(id, x, y) ->
                toLogical x y |> Option.iter (fun (lx, ly) -> dispatch (TouchMove(id, lx, ly)))
            | RawTouchEnd(id, x, y) ->
                toLogical x y |> Option.iter (fun (lx, ly) -> dispatch (TouchEnd(id, lx, ly)))
            | RawTouchCancel(id, x, y) ->
                toLogical x y |> Option.iter (fun (lx, ly) -> dispatch (TouchCancel(id, lx, ly)))
        (plat ()).OnInput(canvasId, onInput)

    [
        ["tick"], tickSub
        ["input"], inputSub
    ]

// ============================================================
// Execution — 将 Draw list 执行到 CanvasRenderingContext2D
// ============================================================

let private roundRectPath (ctx: CanvasRenderingContext2D) x y w h r =
    ctx.beginPath()
    ctx.moveTo(x + r, y)
    ctx.lineTo(x + w - r, y)
    ctx.quadraticCurveTo(x + w, y, x + w, y + r)
    ctx.lineTo(x + w, y + h - r)
    ctx.quadraticCurveTo(x + w, y + h, x + w - r, y + h)
    ctx.lineTo(x + r, y + h)
    ctx.quadraticCurveTo(x, y + h, x, y + h - r)
    ctx.lineTo(x, y + r)
    ctx.quadraticCurveTo(x, y, x + r, y)
    ctx.closePath()

let private executePath (ctx: CanvasRenderingContext2D) (segments: PathSegment list) =
    ctx.beginPath()
    for s in segments do
        match s with
        | MoveTo(x, y) -> ctx.moveTo(x, y)
        | LineTo(x, y) -> ctx.lineTo(x, y)
        | Arc(x, y, r, sa, ea) -> ctx.arc(x, y, r, sa, ea)
        | Ellipse(x, y, rx, ry, rot, sa, ea) -> ctx.ellipse(x, y, rx, ry, rot, sa, ea)
        | QuadraticCurveTo(cpx, cpy, x, y) -> ctx.quadraticCurveTo(cpx, cpy, x, y)
        | BezierCurveTo(c1x, c1y, c2x, c2y, x, y) -> ctx.bezierCurveTo(c1x, c1y, c2x, c2y, x, y)
        | ClosePath -> ctx.closePath()

/// blit 离屏画布。不用 Fable.Browser.Dom 的 drawImage 重载 ——
/// 其参数被 U3 联合限死为 DOM 类型，而小游戏的画布对象不属于任何一支。
[<Emit("$0.drawImage($1,$2,$3,$4,$5)")>]
let inline private drawImageRaw (ctx: CanvasRenderingContext2D) (src: obj) (x: float) (y: float) (w: float) (h: float) : unit = jsNative

/// drawImage 9 参版本：从源矩形（sx,sy,sw,sh）绘制到目标矩形（dx,dy,dw,dh）。
/// 不用 Fable.Browser.Dom 的重载 —— 其参数被 U? 联合限死为 DOM 类型，小游戏画布/图片对象不属于任何一支。
[<Emit("$0.drawImage($1,$2,$3,$4,$5,$6,$7,$8,$9)")>]
let inline private blitImageSrc
    (ctx: CanvasRenderingContext2D) (src: obj)
    (sx: float) (sy: float) (sw: float) (sh: float)
    (dx: float) (dy: float) (dw: float) (dh: float) : unit = jsNative

// 渐变：浏览器与小游戏的 CanvasGradient 类型不在 Fable.Browser.Dom 的 DOM 联合里，
// 用 Emit 直接调用，返回 obj 作为 fillStyle 赋值。
[<Emit("$0.createLinearGradient($1,$2,$3,$4)")>]
let inline private createLinearGradient (ctx: CanvasRenderingContext2D) x0 y0 x1 y1 : obj = jsNative
[<Emit("$0.createRadialGradient($1,$2,$3,$4,$5,$6)")>]
let inline private createRadialGradient (ctx: CanvasRenderingContext2D) x0 y0 r0 x1 y1 r1 : obj = jsNative
[<Emit("$0.addColorStop($1,$2)")>]
let inline private addColorStop (gradient: obj) (offset: float) (color: string) : unit = jsNative
[<Emit("$2.fillStyle = $1")>]
let inline private setFillStyleObj (ctx: CanvasRenderingContext2D) (style: obj) : unit = jsNative
[<Emit("$2.strokeStyle = $1")>]
let inline private setStrokeStyleObj (ctx: CanvasRenderingContext2D) (style: obj) : unit = jsNative
[<Emit("$1.shadowColor = $2")>]
let inline private setShadowColor (ctx: CanvasRenderingContext2D) (color: string) : unit = jsNative

/// 按 Gradient 描述构建 CanvasGradient 并配置色标。
let private buildGradient (ctx: CanvasRenderingContext2D) (g: Gradient) =
    let grad =
        match g with
        | Linear(x0, y0, x1, y1, _) -> createLinearGradient ctx x0 y0 x1 y1
        | Radial(x0, y0, r0, x1, y1, r1, _) -> createRadialGradient ctx x0 y0 r0 x1 y1 r1
    let stops =
        match g with
        | Linear(_, _, _, _, s) | Radial(_, _, _, _, _, _, s) -> s
    for (offset, color) in stops do
        addColorStop grad offset color
    grad

/// 在当前 ctx 变换状态下执行一组绘制操作
let executeOps (ctx: CanvasRenderingContext2D) (ops: Draw list) =
    let savedAlign = ctx.textAlign
    let savedBaseline = ctx.textBaseline
    for op in ops do
        match op with
        | FillRect(x, y, w, h, color) ->
            ctx.fillStyle <- !^color; ctx.fillRect(x, y, w, h)
        | StrokeRect(x, y, w, h, color, lw) ->
            ctx.strokeStyle <- !^color; ctx.lineWidth <- lw; ctx.strokeRect(x, y, w, h)
        | FillCircle(x, y, r, color) ->
            ctx.fillStyle <- !^color; ctx.beginPath(); ctx.arc(x, y, r, 0.0, 2.0 * Math.PI); ctx.fill()
        | FillCircleA(x, y, r, color, alpha) ->
            let prev = ctx.globalAlpha
            ctx.globalAlpha <- alpha
            ctx.fillStyle <- !^color; ctx.beginPath(); ctx.arc(x, y, r, 0.0, 2.0 * Math.PI); ctx.fill()
            ctx.globalAlpha <- prev
        | FillEllipse(x, y, rx, ry, rot, color) ->
            ctx.fillStyle <- !^color; ctx.beginPath(); ctx.ellipse(x, y, rx, ry, rot, 0.0, 2.0 * Math.PI); ctx.fill()
        | StrokeEllipse(x, y, rx, ry, rot, color, lw) ->
            ctx.strokeStyle <- !^color; ctx.lineWidth <- lw
            ctx.beginPath(); ctx.ellipse(x, y, rx, ry, rot, 0.0, 2.0 * Math.PI); ctx.stroke()
        | StrokeCircle(x, y, r, color, lw) ->
            ctx.strokeStyle <- !^color; ctx.lineWidth <- lw
            ctx.beginPath(); ctx.arc(x, y, r, 0.0, 2.0 * Math.PI); ctx.stroke()
        | FillRectGradient(x, y, w, h, g) ->
            setFillStyleObj ctx (buildGradient ctx g)
            ctx.fillRect(x, y, w, h)
        | FillCircleGradient(x, y, r, g) ->
            setFillStyleObj ctx (buildGradient ctx g)
            ctx.beginPath(); ctx.arc(x, y, r, 0.0, 2.0 * Math.PI); ctx.fill()
        | FillRoundRectGradient(x, y, w, h, rad, g) ->
            setFillStyleObj ctx (buildGradient ctx g)
            roundRectPath ctx x y w h rad; ctx.fill()
        | StrokeRectGradient(x, y, w, h, lw, g) ->
            setStrokeStyleObj ctx (buildGradient ctx g)
            ctx.lineWidth <- lw; ctx.strokeRect(x, y, w, h)
        | StrokeCircleGradient(x, y, r, lw, g) ->
            setStrokeStyleObj ctx (buildGradient ctx g)
            ctx.lineWidth <- lw
            ctx.beginPath(); ctx.arc(x, y, r, 0.0, 2.0 * Math.PI); ctx.stroke()
        | StrokeRoundRectGradient(x, y, w, h, rad, lw, g) ->
            setStrokeStyleObj ctx (buildGradient ctx g)
            ctx.lineWidth <- lw; roundRectPath ctx x y w h rad; ctx.stroke()
        | FillText(text, x, y, font, color, align, baseline) ->
            ctx.fillStyle <- !^color; ctx.font <- font; ctx.textAlign <- align; ctx.textBaseline <- baseline; ctx.fillText(text, x, y)
        | StrokeText(text, x, y, font, color, align, baseline, lw) ->
            ctx.strokeStyle <- !^color; ctx.lineWidth <- lw
            ctx.font <- font; ctx.textAlign <- align; ctx.textBaseline <- baseline; ctx.strokeText(text, x, y)
        | OutlineText(text, x, y, font, fill, stroke, align, baseline, lw) ->
            // 先描边后填充，填充覆盖描边内侧，得到带描边的实心文字
            ctx.lineWidth <- lw; ctx.font <- font; ctx.textAlign <- align; ctx.textBaseline <- baseline
            ctx.strokeStyle <- !^stroke; ctx.strokeText(text, x, y)
            ctx.fillStyle <- !^fill; ctx.fillText(text, x, y)
        | FillRoundRect(x, y, w, h, r, color) ->
            ctx.fillStyle <- !^color; roundRectPath ctx x y w h r; ctx.fill()
        | StrokeRoundRect(x, y, w, h, r, color, lw) ->
            ctx.strokeStyle <- !^color; ctx.lineWidth <- lw; roundRectPath ctx x y w h r; ctx.stroke()
        | FillPath(color, segments) ->
            ctx.fillStyle <- !^color; executePath ctx segments; ctx.fill()
        | StrokePath(color, lw, segments) ->
            ctx.strokeStyle <- !^color; ctx.lineWidth <- lw; executePath ctx segments; ctx.stroke()
        | DrawImage(key, (sx, sy, sw, sh), (dx, dy, dw, dh), rotation, alpha) ->
            match Map.tryFind key _images with
            | Some img when img.IsLoaded ->
                let src = img.AsImageSource
                // sw<=0 表示绘制整张图（无切帧），按图片原始尺寸作为源矩形
                let useFull = sw <= 0.0 || sh <= 0.0
                let sxf, syf, swf, shf =
                    if useFull then 0.0, 0.0, float img.Width, float img.Height
                    else sx, sy, sw, sh
                let needsTransform = rotation <> 0.0 || alpha <> 1.0
                if needsTransform then
                    ctx.save()
                    ctx.globalAlpha <- ctx.globalAlpha * alpha
                    // 绕目标矩形中心旋转
                    if rotation <> 0.0 then
                        ctx.translate(dx + dw / 2.0, dy + dh / 2.0)
                        ctx.rotate(rotation)
                        blitImageSrc ctx src sxf syf swf shf (-dw / 2.0) (-dh / 2.0) dw dh
                    else
                        blitImageSrc ctx src sxf syf swf shf dx dy dw dh
                    ctx.restore()
                else
                    blitImageSrc ctx src sxf syf swf shf dx dy dw dh
            | _ -> ()
        | DrawSprite(key, (sx, sy, sw, sh), (x, y), (px, py), (scx, scy), rotation, flipX, flipY, alpha) ->
            match Map.tryFind key _images with
            | Some img when img.IsLoaded ->
                let src = img.AsImageSource
                let useFull = sw <= 0.0 || sh <= 0.0
                let sxf, syf, swf, shf =
                    if useFull then 0.0, 0.0, float img.Width, float img.Height
                    else sx, sy, sw, sh
                let dw = swf * abs scx
                let dh = shf * abs scy
                let needsT = rotation <> 0.0 || alpha <> 1.0 || flipX || flipY || scx < 0.0 || scy < 0.0
                if needsT then
                    ctx.save()
                    ctx.globalAlpha <- ctx.globalAlpha * alpha
                    ctx.translate(x, y)
                    if rotation <> 0.0 then ctx.rotate(rotation)
                    // 翻转通过负缩放实现；锚点在缩放前平移到 (-px, -py)。
                    let fx = if flipX then -1.0 else 1.0
                    let fy = if flipY then -1.0 else 1.0
                    ctx.scale(scx * fx, scy * fy)
                    // ctx.scale 已施加缩放，目标尺寸用未缩放的 swf/shf，避免双重缩放。
                    blitImageSrc ctx src sxf syf swf shf (-px) (-py) swf shf
                    ctx.restore()
                else
                    // pivot (px,py) 是源图像素（与上方变换路径在缩放前平移 -px,-py 等价），
                    // 目标空间的锚点偏移必须乘缩放，否则缩放≠1 时精灵会整体偏离定位点。
                    blitImageSrc ctx src sxf syf swf shf (x - px * scx) (y - py * scy) dw dh
            | _ -> ()
        | DrawImage9(key, l, t, r, b, (dx, dy, dw, dh), alpha) ->
            match Map.tryFind key _images with
            | Some img when img.IsLoaded ->
                let src = img.AsImageSource
                let sw = float img.Width
                let sh = float img.Height
                // 钳制边宽，防止边界和超过图片/目标尺寸。
                let l = max 0.0 (min l (sw * 0.5))
                let r = max 0.0 (min r (sw * 0.5))
                let t = max 0.0 (min t (sh * 0.5))
                let b = max 0.0 (min b (sh * 0.5))
                let midSrcW = max 0.0 (sw - l - r)
                let midSrcH = max 0.0 (sh - t - b)
                let midDstW = max 0.0 (dw - l - r)
                let midDstH = max 0.0 (dh - t - b)
                if alpha <> 1.0 then ctx.globalAlpha <- ctx.globalAlpha * alpha
                // 三行三列九宫格（目标位置以 dst 的 (dx,dy) 为原点叠加）
                let rows = [| (0.0, t, 0.0, t); (t, midSrcH, t, midDstH); (sh - b, b, dh - b, b) |]
                let cols = [| (0.0, l, 0.0, l); (l, midSrcW, l, midDstW); (sw - r, r, dw - r, r) |]
                for (sY, sH, dY, dH) in rows do
                    for (sX, sW, dX, dW) in cols do
                        blitImageSrc ctx src sX sY sW sH (dx + dX) (dy + dY) dW dH
                if alpha <> 1.0 then ctx.globalAlpha <- ctx.globalAlpha / alpha
            | _ -> ()
        | TintImage(key, (sx, sy, sw, sh), (dx, dy, dw, dh), rotation, alpha, tint) ->
            match Map.tryFind key _images with
            | Some img when img.IsLoaded ->
                let src = img.AsImageSource
                let useFull = sw <= 0.0 || sh <= 0.0
                let sxf, syf, swf, shf =
                    if useFull then 0.0, 0.0, float img.Width, float img.Height
                    else sx, sy, sw, sh
                // 保存合成模式/变换/透明度，染色只作用于本 op
                ctx.save()
                ctx.globalAlpha <- ctx.globalAlpha * alpha
                // 先在目标坐标系内画出图片（绕中心旋转）
                if rotation <> 0.0 then
                    ctx.translate(dx + dw / 2.0, dy + dh / 2.0)
                    ctx.rotate(rotation)
                    blitImageSrc ctx src sxf syf swf shf (-dw / 2.0) (-dh / 2.0) dw dh
                    // source-atop：新颜色只落在已有不透明像素上
                    ctx.globalCompositeOperation <- "source-atop"
                    ctx.fillStyle <- !^tint
                    ctx.fillRect(-dw / 2.0, -dh / 2.0, dw, dh)
                else
                    blitImageSrc ctx src sxf syf swf shf dx dy dw dh
                    ctx.globalCompositeOperation <- "source-atop"
                    ctx.fillStyle <- !^tint
                    ctx.fillRect(dx, dy, dw, dh)
                ctx.restore()
            | _ -> ()
        | SetAlpha a -> ctx.globalAlpha <- a
        | ResetAlpha -> ctx.globalAlpha <- 1.0
        | SetLineDash segments -> ctx.setLineDash(segments)
        | SetShadow(color, blur, ox, oy) ->
            setShadowColor ctx color; ctx.shadowBlur <- blur
            ctx.shadowOffsetX <- ox; ctx.shadowOffsetY <- oy
        | ResetShadow ->
            ctx.shadowBlur <- 0.0; ctx.shadowOffsetX <- 0.0; ctx.shadowOffsetY <- 0.0
        | SetComposite c -> ctx.globalCompositeOperation <- c
        | ResetComposite -> ctx.globalCompositeOperation <- "source-over"
        | Save -> ctx.save()
        | Restore -> ctx.restore()
        | Translate(dx, dy) -> ctx.translate(dx, dy)
        | Rotate a -> ctx.rotate(a)
        | Scale(sx, sy) -> ctx.scale(sx, sy)
        | ClipRect(x, y, w, h) ->
            ctx.beginPath(); ctx.rect(x, y, w, h); ctx.clip()
        | ClipRoundRect(x, y, w, h, r) ->
            roundRectPath ctx x y w h r; ctx.clip()
        | ClipPath segments ->
            executePath ctx segments; ctx.clip()
    ctx.textAlign <- savedAlign
    ctx.textBaseline <- savedBaseline
    ctx.globalAlpha <- 1.0

// ============================================================
// RenderTexture — 离屏渲染目标
// ============================================================
// 由平台创建的离屏画布，可把任意 Draw list 渲染进去，
// 再通过 registerRenderTexture 注册为图片源，供 drawImage/drawSprite 使用。
// 浏览器与小游戏同构（底层均走 IPlatformSurface.CreateOffscreen）。

type RenderTexture = {
    Canvas: IPlatformCanvas
    Width: int
    Height: int
}

type private RenderTextureImage(rt: RenderTexture) =
    interface IImage with
        member _.AsImageSource = rt.Canvas.AsImageSource
        member _.IsLoaded = true
        member _.Width = rt.Width
        member _.Height = rt.Height

/// 创建一张 w×h 的离屏渲染目标（尺寸会被夹紧到 >=1）
let createRenderTexture (w: int) (h: int) : RenderTexture =
    let cw = max 1 w
    let ch = max 1 h
    let canvas = (plat ()).CreateOffscreen(cw, ch)
    canvas.PixelW <- cw
    canvas.PixelH <- ch
    { Canvas = canvas; Width = cw; Height = ch }

/// 清空并把 ops 渲染到 RenderTexture（重置为单位变换）
let renderToRenderTexture (rt: RenderTexture) (ops: Draw list) =
    let ctx = rt.Canvas.Context
    ctx.setTransform(1.0, 0.0, 0.0, 1.0, 0.0, 0.0)
    ctx.clearRect(0.0, 0.0, float rt.Width, float rt.Height)
    executeOps ctx ops

/// 将 RenderTexture 注册为命名图片源，之后可用该 key 调用 drawImage/drawSprite
let registerRenderTexture key (rt: RenderTexture) =
    registerImage key (RenderTextureImage(rt) :> IImage)

/// 注销此前注册的 RenderTexture 图片源
let unregisterRenderTexture key = unregisterImage key

// ============================================================
// Text — 测量与折行
// ============================================================
//
// 文字排版需要 measureText，而它依赖 2D 上下文。这里惰性创建一张 1×1 离屏画布
// 专做测量（与主画布/DPR 无关，measureText 返回的是 CSS 逻辑像素宽度），浏览器与小游戏同构。

let mutable private _measureCtx: CanvasRenderingContext2D option = None

let private measureCtx () : CanvasRenderingContext2D =
    match _measureCtx with
    | Some ctx -> ctx
    | None ->
        let canvas = (plat ()).CreateOffscreen(1, 1)
        canvas.PixelW <- 1; canvas.PixelH <- 1
        let ctx = canvas.Context
        _measureCtx <- Some ctx
        ctx

[<Emit("$0.measureText($1).width")>]
let inline private measureWidth (ctx: CanvasRenderingContext2D) (text: string) : float = jsNative

/// 测量文本在指定 font 下的宽度（逻辑像素）
let measureText (font: string) (text: string) : float =
    let ctx = measureCtx ()
    ctx.font <- font
    measureWidth ctx text

/// 按最大宽度把单行文本折成多行（贪心算法，按空格/单词折行；无空格的长串按字符硬折）。
/// 返回的每段宽度均 <= maxWidth（除非单个「词」本身就超过 maxWidth，此时原样保留一段）。
let wrapText (font: string) (maxWidth: float) (text: string) : string list =
    let ctx = measureCtx ()
    ctx.font <- font
    let widthOf s = measureWidth ctx s
    let isSpace c = c = ' ' || c = '\t'
    // 先按显式换行切分，再对每段做宽度折行
    let hardLines = text.Replace("\r\n", "\n").Split('\n')
    [ for hard in hardLines do
        if hard.Length = 0 then
            yield ""
        else
            let words =
                // 保留空格作为分界：把字符串切成「词 + 尾随空格」片段
                let result = System.Collections.Generic.List<string>()
                let buf = System.Text.StringBuilder()
                for ch in hard do
                    if isSpace ch then
                        if buf.Length > 0 then result.Add(buf.ToString()); buf.Clear() |> ignore
                        result.Add(string ch)
                    else buf.Append ch |> ignore
                if buf.Length > 0 then result.Add(buf.ToString())
                result |> Seq.toList
            let mutable cur = ""
            for w in words do
                let candidate = cur + w
                if cur.Length = 0 || widthOf candidate <= maxWidth then
                    cur <- candidate
                else
                    // 当前行放不下这个词
                    if cur.TrimEnd().Length > 0 then yield cur.TrimEnd()
                    // 单个词就超宽：按字符硬折
                    if widthOf w > maxWidth then
                        let mutable chunk = ""
                        for ch in w do
                            let cc = chunk + string ch
                            if chunk.Length = 0 || widthOf cc <= maxWidth then chunk <- cc
                            else yield chunk; chunk <- string ch
                        cur <- chunk
                    else
                        cur <- w
            if cur.Length > 0 then yield cur.TrimEnd() ]

/// 折行后逐行生成 FillText 图元（x 为起点，y 为首行基线，lineHeight 为行高）。
/// align/baseline 透传给每一行。
let fillTextWrapped (font: string) (color: string) (x: float) (y: float) (maxWidth: float) (lineHeight: float) (text: string) : Draw list =
    wrapText font maxWidth text
    |> List.mapi (fun i line ->
        FillText(line, x, y + float i * lineHeight, font, color, "left", "top"))

// ============================================================
// Offscreen Canvas Cache — 每层一个离屏画布
// ============================================================
//
// 未变化的图层直接从离屏画布 blit（GPU 加速），无需重绘。
// 仅变化的图层才重新执行 Draw ops 到离屏画布。
// alwaysRedraw 层不参与缓存，每帧直接画进主画布（省一次全屏 clear + 一次 blit）。

/// 在 ctx 当前变换下应用图层级 translate / scale / clip 并执行 ops
let private applyLayer (ctx: CanvasRenderingContext2D) (layer: Layer) =
    ctx.save()
    match layer.translate with Some(dx, dy) -> ctx.translate(dx, dy) | None -> ()
    match layer.scale with Some(sx, sy) -> ctx.scale(sx, sy) | None -> ()
    match layer.clip with
    | Some(x, y, w, h) -> ctx.beginPath(); ctx.rect(x, y, w, h); ctx.clip()
    | None -> ()
    executeOps ctx layer.ops
    ctx.restore()

/// 离屏烘焙专用：仅应用 clip（世界坐标）并执行 ops。
/// 图层级 translate / scale 不参与烘焙——它们表达的是「世界 → 屏幕」的相机变换，
/// 烘焙须把世界坐标原样烤进离屏位图；该变换改在合成 blit 时叠加（见 diffAndComposite），
/// 这样相机移动 / 缩放只移动同一张位图，version 不变、离屏缓存持续命中。
let private applyLayerBake (ctx: CanvasRenderingContext2D) (layer: Layer) =
    ctx.save()
    match layer.clip with
    | Some(x, y, w, h) -> ctx.beginPath(); ctx.rect(x, y, w, h); ctx.clip()
    | None -> ()
    executeOps ctx layer.ops
    ctx.restore()

let private renderLayerToOffscreen (entry: CacheEntry) (dpr: float) (t: ViewTransform) (layer: Layer) =
    let ctx = entry.Ctx
    // 清空离屏画布（只有 bounds 覆盖的物理像素）
    ctx.setTransform(1.0, 0.0, 0.0, 1.0, 0.0, 0.0)
    ctx.clearRect(0.0, 0.0, float entry.PhysW, float entry.PhysH)
    // 应用 DPR × ViewTransform 缩放，并把 bounds 左上角平移到离屏原点
    let k = dpr * t.Scale
    ctx.setTransform(k, 0.0, 0.0, k, -entry.BoundsX * k, -entry.BoundsY * k)
    applyLayerBake ctx layer

// ============================================================
// Diff + Composite — 核心算法
// ============================================================
//
// 1. 静态层：与上一帧比较（有 version 时只比 version）→ 命中缓存则跳过，否则重绘到离屏画布
// 2. 按顺序合成：静态层 blit，动态层（alwaysRedraw）直接绘制

let private diffAndComposite
    (mainCtx: CanvasRenderingContext2D)
    (dpr: float)
    (canvasW: float)
    (canvasH: float)
    (scene: Scene) =

    let t = scene.transform
    let logicalW = t.ViewW / t.Scale
    let logicalH = t.ViewH / t.Scale
    let fullPhysW = canvasW * dpr
    let fullPhysH = canvasH * dpr

    // 变换是否变化（窗口 resize 时 ViewTransform 变 → 离屏尺寸变 → 全部重绘）
    let transformChanged =
        match _prevTransform with
        | Some pt -> pt <> t
        | None -> true
    if transformChanged then Diag.bump "transformChanged"

    // 静态层 key 集合（用于清理过期缓存；动态层不缓存）
    let mutable currentKeys = Set.empty

    // 逐层 diff + 渲染（仅静态层）
    for layer in scene.layers do
        if not layer.alwaysRedraw then
            currentKeys <- Set.add layer.key currentKeys
            let bx, by, bw, bh =
                match layer.bounds with
                | Some(x, y, w, h) -> x, y, w, h
                | None -> 0.0, 0.0, logicalW, logicalH
            let physW = int (ceil (bw * t.Scale * dpr))
            let physH = int (ceil (bh * t.Scale * dpr))
            let cached = Map.tryFind layer.key _layerCache
            let contentChanged =
                match cached with
                | None -> true
                | Some e ->
                    match layer.version, e.Layer.version with
                    // 有 version：只比廉价键，跳过 ops 结构深比较
                    | Some v, Some pv -> v <> pv
                    | _ -> e.Layer <> layer
            let geometryChanged =
                match cached with
                | None -> true
                | Some e -> e.PhysW <> physW || e.PhysH <> physH || e.BoundsX <> bx || e.BoundsY <> by

            if transformChanged || contentChanged || geometryChanged then
                Diag.bump ("layerRedraw:" + layer.key)
                if geometryChanged then Diag.bump ("layerGeomChange:" + layer.key)
                let entry =
                    match cached with
                    | Some e when e.PhysW = physW && e.PhysH = physH ->
                        // 复用画布，只更新内容与区域信息
                        { e with Layer = layer; BoundsX = bx; BoundsY = by; BoundsW = bw; BoundsH = bh }
                    | _ ->
                        // 创建新离屏画布
                        let canvas = (plat ()).CreateOffscreen(physW, physH)
                        { Canvas = canvas; Ctx = canvas.Context; Layer = layer
                          BoundsX = bx; BoundsY = by; BoundsW = bw; BoundsH = bh
                          PhysW = physW; PhysH = physH }
                renderLayerToOffscreen entry dpr t layer
                _layerCache <- _layerCache.Add(layer.key, entry)

    // 清理不在当前场景中的缓存条目（仅在层集合发生变化时重建 Map）
    if _layerCache.Count <> currentKeys.Count then
        _layerCache <- _layerCache |> Map.filter (fun k _ -> Set.contains k currentKeys)

    // ---- 合成到主画布 ----
    // 1. 清屏。
    //    整幅背景填充只有在没人铺满视口时才有必要。有 opaque 覆盖层时，那一遍 fillRect
    //    会被随后的 blit 全部盖掉 —— 却照样要刷满每一个物理像素，等于把每帧的填充带宽
    //    翻了一倍。此时只补 letterbox 黑边即可，而黑边内容恒定，只在变换改变或
    //    backing store 被重写（会清空画布）后才需要重画。
    mainCtx.setTransform(1.0, 0.0, 0.0, 1.0, 0.0, 0.0)
    mainCtx.fillStyle <- !^scene.background
    // 平移量取整到整数物理像素：letterbox 居中算出的偏移通常是小数（如 0.71px），
    // 此时每一次 blit 与每一个图形都落在半个像素上，浏览器必须做双线性重采样，
    // 整幅画面因此永久性发虚（这与抖动无关，是静态画质损失），且错失整数对齐的快速 blit 路径。
    // 取整最多让画面整体位移不到 1 物理像素，肉眼不可辨。
    let ox = round (dpr * t.OffsetX)
    let oy = round (dpr * t.OffsetY)
    let viewportCovered =
        // 逻辑视口尺寸是由 ViewW / Scale 反算出来的，带浮点残差，
        // 直接用 >= 比较会偶发漏判并退回全屏填充，故留 0.5 逻辑像素容差。
        let tol = 0.5
        scene.layers
        |> List.exists (fun l ->
            l.opaque
            && (match l.alpha with Some a -> a >= 1.0 | None -> true)
            && (match l.bounds with
                | None -> true
                | Some(x, y, w, h) ->
                    x <= tol && y <= tol && w >= logicalW - tol && h >= logicalH - tol))
    if viewportCovered then
        if transformChanged || _canvasCleared then
            // 视口矩形向内收（floor），让黑边略微压到覆盖层边缘之上；
            // 黑边先画、图层后画，这点重叠会被盖住，但能杜绝取整产生的未着色缝隙。
            let vw = floor (t.ViewW * dpr)
            let vh = floor (t.ViewH * dpr)
            let fill x y w h = if w > 0.0 && h > 0.0 then mainCtx.fillRect(x, y, w, h)
            fill 0.0 0.0 fullPhysW oy                                  // 上
            fill 0.0 (oy + vh) fullPhysW (fullPhysH - oy - vh)          // 下
            fill 0.0 oy ox vh                                          // 左
            fill (ox + vw) oy (fullPhysW - ox - vw) vh                 // 右
            Diag.bump "letterboxRepaint"
    else
        mainCtx.fillRect(0.0, 0.0, fullPhysW, fullPhysH)
        Diag.bump "fullClear"
    _canvasCleared <- false
    // 2. 应用 ViewTransform（逻辑坐标 → 主画布物理像素）
    mainCtx.setTransform(dpr * t.Scale, 0.0, 0.0, dpr * t.Scale, ox, oy)
    // 3. 按顺序合成
    for layer in scene.layers do
        match layer.alpha with
        | Some a -> mainCtx.globalAlpha <- a
        | None -> mainCtx.globalAlpha <- 1.0
        if layer.alwaysRedraw then
            // 动态层：直接画进主画布，跳过离屏往返
            applyLayer mainCtx layer
        else
            match Map.tryFind layer.key _layerCache with
            | Some e ->
                // 静态层：离屏位图按世界坐标（bounds 左上角）blit，再叠加图层级相机变换。
                // 烘焙阶段已剥离 translate/scale（见 applyLayerBake），此处与动态层的
                // applyLayer 保持同一套「世界 → 屏幕」矩阵，两种层在相机下表现一致。
                mainCtx.save()
                match layer.translate with Some(dx, dy) -> mainCtx.translate(dx, dy) | None -> ()
                match layer.scale with Some(sx, sy) -> mainCtx.scale(sx, sy) | None -> ()
                drawImageRaw mainCtx e.Canvas.AsImageSource e.BoundsX e.BoundsY e.BoundsW e.BoundsH
                mainCtx.restore()
            | None -> ()
    mainCtx.globalAlpha <- 1.0
    mainCtx.setTransform(1.0, 0.0, 0.0, 1.0, 0.0, 0.0)

    // 保存变换供下一帧 diff
    _prevTransform <- Some t

// ============================================================
// Hit Detection
// ============================================================

/// 获取上一次渲染的 ViewTransform（供 update 中坐标转换使用）
let getLastTransform () : ViewTransform option = _lastTransform

/// 在按钮列表中查找命中项（逻辑坐标），返回其绑定的消息
let private hitButton (buttons: ButtonDef<'msg> list) (lx: float) (ly: float) : 'msg option =
    buttons
    |> List.tryPick (fun b ->
        if lx >= b.X && lx <= b.X + b.W && ly >= b.Y && ly <= b.Y + b.H then b.Msg else None)

// ============================================================
// Middleware
// ============================================================

/// withCanvas2DDiff 配置
type Canvas2DDiffConfig<'model, 'msg> = {
    CanvasId: string
    /// Render 返回声明式 Scene + 按钮列表（ctx 可用于 measureText 布局）
    Render: CanvasRenderingContext2D -> float -> float -> 'model -> Scene * ButtonDef<'msg> list
    /// 有效缩放（dpr × letterbox 缩放）上限，超出部分只是白烧像素带宽。
    /// None = 不钳制（始终按设备像素密度渲染，画质优先）。
    /// 建议取整数以让逻辑像素与物理像素对齐：纯色块 / 圆形 / 大字画风 2.0 足够；
    /// 含 1px 描边或小号文字取 3.0；矢量线稿 / 像素风建议 None。
    /// 回退后的 dpr 恒被夹在 [1.0, 设备 dpr] 内，不会欠采样。
    MaxRenderScale: float option
}

/// 包装 Program：在每次 setState 后请求一次 DSL diff 渲染。
/// 主画布需已由宿主提供（浏览器端即静态 HTML 中的 <canvas>，无需 React）。
/// 按钮命中检测在此注册：引擎自行从平台的按下 / 抬起事件合成 tap
/// （不依赖宿主的 click 事件，小游戏环境同样可用），命中时直接派发按钮消息。
/// 按钮列表以闭包变量保存，类型安全、无需 unbox。
///
/// 渲染按平台帧回调合并：Elmish 每条消息都会触发 setState，
/// 而 mousemove / keydown 在一帧内可能派发多次，逐条全量重绘会把单帧耗时翻数倍并导致掉帧。
/// 这里只记录最新 model，每个动画帧最多渲染一次。
let withCanvas2DDiff (config: Canvas2DDiffConfig<'model, 'msg>) (program: Program<unit, 'model, 'msg, 'view>) =
    let baseSetState = Program.setState program
    // 上一帧渲染出的按钮（tap 命中检测用，订阅闭包每帧读取此可变值的最新内容）
    let mutable buttons: ButtonDef<'msg> list = []
    // 按下起点（逻辑坐标）；抬起时位移在阈值内才算 tap
    let mutable tapOrigin: (float * float) option = None
    /// tap 判定的最大位移（逻辑像素）：超出则视为拖拽 / 滑动，不触发按钮
    let tapSlop = 10.0

    // tap 命中订阅：与引擎输入订阅同源于 window 输入事件，自行从按下 / 抬起合成 tap，
    // 命中时派发按钮消息。注册为 Elmish 订阅（而非在首帧渲染里惰性绑定），使其 IDisposable
    // 纳入 Subs.Fx.stop 统一清理，避免 Program 终止后 window 监听残留、闭包持有的旧
    // dispatch / model 无法 GC。OnInput 直接在 window 上绑定，canvas 尚未就绪时事件仅被
    // 丢弃，故订阅即时绑定与原先的首帧惰性绑定可观察行为等价。
    let tapSub : Sub<'msg> =
        [ ["tap"], fun dispatch ->
            let onInput input =
                let toLogical x y = _lastTransform |> Option.map (fun t -> screenToLogical t x y)
                match input with
                | RawPointerDown(x, y) -> tapOrigin <- toLogical x y
                | RawPointerUp(x, y) ->
                    match tapOrigin, toLogical x y with
                    | Some(ox, oy), Some(lx, ly)
                        when abs (lx - ox) <= tapSlop && abs (ly - oy) <= tapSlop ->
                        hitButton buttons lx ly |> Option.iter dispatch
                    | _ -> ()
                    tapOrigin <- None
                | _ -> ()
            (plat ()).OnInput(config.CanvasId, onInput) ]

    let render (model: 'model) =
        match ensureSurface config.CanvasId with
        | None -> ()
        | Some s ->
            let cw, ch = s.CssW, s.CssH
            if cw <= 0.0 || ch <= 0.0 then
                // 极端情况：canvas 尚未布局完成，跳过本帧
                ()
            else
                // 先取 Scene：需要其 letterbox 缩放来决定渲染分辨率
                let scene, btns = Diag.timed "opsMs" (fun () -> config.Render s.Ctx cw ch model)
                // DPR 每帧现取（廉价属性读取），跨屏拖动 / 系统缩放后自动跟随。
                let dpr = resolveDpr config.MaxRenderScale scene.transform.Scale
                Diag.sample "dpr" dpr
                // backing store 只能是整数像素，故目标尺寸必须先取整再与现值比较。
                // 否则 dpr 为非整数时（如 1136 × 1.06 = 1204.8）写入被截断成 1204，
                // 下一帧又拿 1204 与 1204.8 比较、判定不等，于是每帧都重建 backing store ——
                // 而这会清空画布并触发 GPU 重分配，本身就是长帧来源。
                let targetW = round (cw * dpr)
                let targetH = round (ch * dpr)
                // 「窗口缩小则抖动减轻」指向填充带宽 / GPU 光栅化，而这些都发生在 JS 计时之外
                // （Canvas2D 调用只是把命令入队，真正的光栅化在 JS 返回后才做，故 drawMs 再小也不能免责）。
                // 这里记录每帧实际填充的物理像素数与亚像素偏移，用来判定抖动是否随面积增长。
                if Diag.enabled then
                    // 透出总缩放给游戏侧：亚像素取整抖动只在设备像素尺度可见，
                    // 而 Render 层只有逻辑坐标，无法自行换算。
                    Diag.viewScale <- dpr * scene.transform.Scale
                    Diag.sample "megaPixels" (targetW * targetH / 1e6)
                    Diag.sample "viewScale" scene.transform.Scale
                    // letterbox 偏移在取整前的小数部分。合成阶段已把平移量 round 到整数
                    // 物理像素，故此值只表征「若不取整会有多大亚像素偏移」，用于确认取整
                    // 修复是否仍在发挥作用（数值越大说明不取整的话画面越虚）；
                    // 它已不再影响实际渲染，不要再据此判断抖动。
                    let fx = scene.transform.OffsetX * dpr
                    Diag.sample "offsetFracAvoided" (abs (fx - floor fx))
                if float s.Canvas.PixelW <> targetW || float s.Canvas.PixelH <> targetH then
                    // 写 backing store 尺寸会清空画布并触发 GPU 重分配，是典型的长帧来源
                    Diag.bump "canvasResize"
                    s.Canvas.PixelW <- int targetW
                    s.Canvas.PixelH <- int targetH
                    // 画布已被清空 → 通知合成阶段补画一次 letterbox 黑边
                    _canvasCleared <- true
                // diff + 合成
                Diag.timed "drawMs" (fun () -> diffAndComposite s.Ctx dpr cw ch scene)
                // tick 派发 → 本帧真正画完之间的延迟
                if Diag.enabled && _lastTickAt > 0.0 then
                    Diag.sample "tick2drawMs" (Diag.now () - _lastTickAt)
                // 更新命中检测所需状态
                _lastTransform <- Some scene.transform
                buttons <- btns

    // 帧合并：同一帧内多条消息只保留最后一个 model，帧回调里渲染一次
    let mutable pending: 'model option = None
    let mutable scheduled = false
    let frame (_: float) =
        scheduled <- false
        match pending with
        | Some m ->
            pending <- None
            Diag.bump "renders"
            render m
        | None -> ()
    let schedule (model: 'model) =
        // 已有待渲染 model 却又来了新的：说明同一帧内多条消息，旧 model 被丢弃（正常合并）
        if pending.IsSome then Diag.bump "coalesced"
        pending <- Some model
        if not scheduled then
            scheduled <- true
            (plat ()).RequestFrame frame

    let setState (model: 'model) (dispatch: Dispatch<'msg>) =
        // 1. 先执行原 setState（view 返回 unit 时为空操作）
        baseSetState model dispatch
        // 2. 请求本帧渲染
        schedule model
    program
    |> Program.withSetState setState
    // 把 tap 命中订阅并入 Program 订阅表，使 Program 终止时随 tick/input 一并 Dispose
    |> Program.mapSubscription (fun existing model ->
        Sub.batch [ existing model; tapSub ])
