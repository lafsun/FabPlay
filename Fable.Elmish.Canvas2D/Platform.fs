/// 平台抽象层：Canvas2D 引擎与宿主环境（浏览器 / 微信小游戏 / 抖音小游戏 …）之间的唯一接缝。
///
/// 引擎自身不出现任何 window / document 引用，全部宿主能力经此接口取得。
/// 核心包内置浏览器实现并作为默认值；其他宿主在 Program.run 之前调用 install 注入自己的实现。
module Fable.Elmish.Canvas2DPlatform

open System
open Browser.Types

/// 平台画布句柄。
/// Context 复用 CanvasRenderingContext2D 类型 —— 小游戏的 2D context API 与浏览器同构，
/// 由平台实现负责 unbox（Fable 中类型标注会被完全擦除，不产生任何 DOM 依赖）。
type IPlatformCanvas =
    abstract Context: CanvasRenderingContext2D
    /// backing store 物理像素尺寸
    abstract PixelW: int with get, set
    abstract PixelH: int with get, set
    /// 作为 drawImage 源参数时的原始对象（浏览器为 HTMLCanvasElement，小游戏为宿主 Canvas 对象）
    abstract AsImageSource: obj

/// 画布视口：相对指针坐标系的偏移 + CSS 尺寸
type Viewport = {
    Left: float
    Top: float
    CssW: float
    CssH: float
}

/// 已加载的图片资源句柄。
/// 浏览器为 HTMLImageElement，小游戏为 tt.createImage() / wx.createImage() 返回对象 ——
/// 二者均与 canvas drawImage 的源参数同构。由平台实现负责 unbox。
/// Godot 端有自己的纹理体系，不走此接口。
type IImage =
    /// 作为 drawImage 源参数时的原始对象
    abstract AsImageSource: obj
    /// 图片是否已加载完成（完成后才可绘制，否则 drawImage 在部分平台会抛异常或画空白）
    abstract IsLoaded: bool
    /// 图片原始像素宽（加载完成后有效）
    abstract Width: int
    /// 图片原始像素高（加载完成后有效）
    abstract Height: int

/// 归一化输入事件。平台实现负责把鼠标 / 触摸统一到这里。
/// 指针坐标一律相对画布左上角、以 CSS 像素为单位。
type RawInput =
    /// modified = 是否带 Ctrl / Meta 修饰（组合键需放行给宿主）；
    /// preventDefault 由平台提供，小游戏无此概念时传 ignore
    | RawKeyDown of key: string * modified: bool * preventDefault: (unit -> unit)
    | RawKeyUp of key: string
    | RawPointerMove of x: float * y: float
    | RawPointerDown of x: float * y: float
    | RawPointerUp of x: float * y: float
    /// 多点触控：id 为平台触点标识（浏览器 identifier / 小游戏 identifier），
    /// x/y 为相对画布左上角的 CSS 像素坐标。首点也会同时派发生 RawPointer* 以兼容单指针逻辑。
    | RawTouchStart of id: float * x: float * y: float
    | RawTouchMove of id: float * x: float * y: float
    | RawTouchEnd of id: float * x: float * y: float
    | RawTouchCancel of id: float * x: float * y: float

/// 一个手柄的每帧快照（轮询模型，非事件）。
/// Buttons / Axes 的索引遵循「标准游戏手柄」排布（W3C Standard Gamepad）：
/// 按钮 0=A/× 1=B/○ 2=X/□ 3=Y/△ 4=L1 5=R1 6=L2 7=R2 8=Select/Back 9=Start/Options
/// 10=L3 11=R3 12=上 13=下 14=左 15=右 16=Home；摇杆轴 0=L-X 1=L-Y 2=R-X 3=R-Y。
/// ButtonValues 已统一为 0..1 浮点（数字键为 0/1，模拟扳机为压力值），免去调用方处理 touched/pressed 双字段。
type RawGamepad = {
    /// 设备逻辑索引（W3C 规范固定 0..3，与数组位置一致；断线后该槽位为 null）
    Index: int
    /// 设备标识字符串（如 "Xbox 360 Controller"），仅作调试 / 按键提示用
    Id: string
    /// 每按钮的 0..1 压力值
    ButtonValues: float array
    /// 每摇杆轴的 -1..1 值
    Axes: float array
}

/// 宿主环境能力集
type IPlatformSurface =
    /// 取主画布；宿主尚未就绪时返回 None（引擎会在后续帧重试）
    abstract TryGetMain: canvasId: string -> IPlatformCanvas option
    /// 释放已缓存的主画布句柄，使下一次 TryGetMain 重新解析画布。
    /// 宿主画布被销毁并重建（如 Web 壳移除再重新挂载 canvas / iframe）后调用，
    /// 避免继续返回指向已分离 DOM 节点的过期句柄。单画布宿主（小游戏）可实现为空操作。
    abstract ResetMainCanvas: unit -> unit
    /// 创建离屏画布（图层缓存用）
    abstract CreateOffscreen: w: int * h: int -> IPlatformCanvas
    /// 主画布视口；未就绪返回 None。实现方需自行缓存，避免每帧强制同步布局
    abstract TryGetViewport: unit -> Viewport option
    /// 设备像素比（引擎每帧现取，故实现应为廉价读取）
    abstract Dpr: float
    /// 请求下一动画帧，回调参数为毫秒时间戳
    abstract RequestFrame: callback: (float -> unit) -> unit
    /// 创建一个图片对象并开始加载 src。
    /// onLoad 加载成功时回调（可安全绘制），onError 加载失败时回调（参数为错误信息）。
    /// 实现需保证 onLoad / onError 只触发一次；返回的 IImage 立即可被 DrawImage 引用，
    /// 但在 IsLoaded 为 true 前引擎不会真正绘制。
    abstract CreateImage: src: string * onLoad: (unit -> unit) * onError: (string -> unit) -> IImage
    /// 订阅归一化输入事件；Dispose 时解绑。
    /// canvasId 用于换算指针坐标所需的画布视口（订阅可能早于首次渲染建立）。
    abstract OnInput: canvasId: string * handler: (RawInput -> unit) -> IDisposable
    /// 轮询当前连接的手柄（轮询模型，由引擎每帧调用）。
    /// 不支持手柄的宿主返回空数组（小游戏无统一标准 Gamepad API）。
    abstract PollGamepads: unit -> RawGamepad array

let mutable private _platform: IPlatformSurface option = None

/// 注入平台实现。必须在 Program.run 之前调用；未调用时引擎回退到内置的浏览器实现。
let install (p: IPlatformSurface) = _platform <- Some p

/// 当前已注入的实现（None = 使用引擎内置的浏览器实现）
let tryCurrent () = _platform
