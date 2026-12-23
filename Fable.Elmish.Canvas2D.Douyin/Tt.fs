/// 抖音小游戏 tt.* API 绑定。小游戏运行环境无 BOM / DOM，全部能力经全局 tt 对象取得。
/// 这里只绑定 IPlatformSurface 所需的最小子集。
module Fable.Elmish.Canvas2DDouyin.Tt

open Fable.Core

/// tt.createCanvas() 返回的画布对象。
/// 首次调用返回上屏画布（与屏幕等宽等高），之后每次调用返回离屏画布。
type Canvas =
    abstract width: int with get, set
    abstract height: int with get, set
    abstract getContext: string -> obj

/// tt.getSystemInfoSync() 的返回值子集。所有宽高单位为逻辑像素。
type SystemInfo =
    abstract screenWidth: float
    abstract screenHeight: float
    abstract windowWidth: float
    abstract windowHeight: float
    abstract pixelRatio: float

/// tt.createImage() 返回的图片对象。与 wx.createImage 同构：
/// 设置 src 后开始加载，加载完成触发 onload，失败触发 onerror。
type Image =
    abstract src: string with get, set
    abstract width: float with get, set
    abstract height: float with get, set
    abstract onload: (unit -> unit) with get, set
    abstract onerror: (obj -> unit) with get, set

/// 触点。文档保证 screenX / screenY（相对屏幕边沿的逻辑像素）。
type Touch =
    abstract identifier: float
    abstract screenX: float
    abstract screenY: float

type TouchEvent =
    abstract touches: Touch array
    abstract changedTouches: Touch array
    abstract timeStamp: float

[<Emit("tt.createCanvas()")>]
let createCanvas () : Canvas = jsNative

[<Emit("tt.createImage()")>]
let createImage () : Image = jsNative

[<Emit("tt.getSystemInfoSync()")>]
let getSystemInfoSync () : SystemInfo = jsNative

[<Emit("tt.onTouchStart($0)")>]
let onTouchStart (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("tt.onTouchMove($0)")>]
let onTouchMove (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("tt.onTouchEnd($0)")>]
let onTouchEnd (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("tt.onTouchCancel($0)")>]
let onTouchCancel (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("tt.offTouchStart($0)")>]
let offTouchStart (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("tt.offTouchMove($0)")>]
let offTouchMove (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("tt.offTouchEnd($0)")>]
let offTouchEnd (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("tt.offTouchCancel($0)")>]
let offTouchCancel (callback: TouchEvent -> unit) : unit = jsNative

/// 小游戏环境的全局 requestAnimationFrame（等价于 GameGlobal.requestAnimationFrame）
[<Emit("requestAnimationFrame($0)")>]
let requestAnimationFrame (callback: float -> unit) : unit = jsNative

// ============================================================
// 音频：tt.createInnerAudioContext()
// ============================================================

/// tt.createInnerAudioContext() 返回的音频实例（与微信同构）。
type InnerAudioContext =
    abstract src: string with get, set
    abstract loop: bool with get, set
    abstract volume: float with get, set
    abstract muted: bool with get, set
    abstract autoplay: bool with get, set
    abstract play: unit -> unit
    abstract pause: unit -> unit
    abstract stop: unit -> unit
    abstract seek: float -> unit
    abstract destroy: unit -> unit
    abstract onEnded: (unit -> unit) -> unit
    abstract offEnded: (unit -> unit) -> unit

[<Emit("tt.createInnerAudioContext()")>]
let createInnerAudioContext () : InnerAudioContext = jsNative

// ============================================================
// 存储：tt.getStorageSync / setStorageSync / removeStorageSync / clearStorageSync
// ============================================================

[<Emit("tt.getStorageSync($0)")>]
let getStorageSync (key: string) : string = jsNative

[<Emit("tt.setStorageSync($0, $1)")>]
let setStorageSync (key: string) (value: string) : unit = jsNative

[<Emit("tt.removeStorageSync($0)")>]
let removeStorageSync (key: string) : unit = jsNative

[<Emit("tt.clearStorageSync()")>]
let clearStorageSync () : unit = jsNative

// ============================================================
// 振动：tt.vibrateShort / vibrateLong
// ============================================================

[<Emit("tt.vibrateShort({type:'medium'})")>]
let vibrateShort () : unit = jsNative

[<Emit("tt.vibrateLong()")>]
let vibrateLong () : unit = jsNative
