/// 微信小游戏 wx.* API 绑定。小游戏运行环境无 BOM / DOM，全部能力经全局 wx 对象取得。
/// 这里只绑定 IPlatformSurface 所需的最小子集。
module Fable.Elmish.Canvas2DWeChat.Wx

open Fable.Core

/// wx.createCanvas() 返回的画布对象。
/// 首次调用返回上屏画布（与屏幕等宽等高），之后每次调用返回离屏画布。
type Canvas =
    abstract width: int with get, set
    abstract height: int with get, set
    abstract getContext: string -> obj

/// wx.getSystemInfoSync() 的返回值子集。所有宽高单位为逻辑像素。
type SystemInfo =
    abstract screenWidth: float
    abstract screenHeight: float
    abstract windowWidth: float
    abstract windowHeight: float
    abstract pixelRatio: float

/// wx.createImage() 返回的图片对象：设置 src 后开始加载，
/// 加载完成触发 onload，失败触发 onerror。
type Image =
    abstract src: string with get, set
    abstract width: float with get, set
    abstract height: float with get, set
    abstract onload: (unit -> unit) with get, set
    abstract onerror: (obj -> unit) with get, set

/// 触点。文档保证 clientX / clientY（相对可视区域边沿的逻辑像素）。
type Touch =
    abstract identifier: float
    abstract clientX: float
    abstract clientY: float

type TouchEvent =
    abstract touches: Touch array
    abstract changedTouches: Touch array
    abstract timeStamp: float

[<Emit("wx.createCanvas()")>]
let createCanvas () : Canvas = jsNative

[<Emit("wx.createImage()")>]
let createImage () : Image = jsNative

[<Emit("wx.getSystemInfoSync()")>]
let getSystemInfoSync () : SystemInfo = jsNative

[<Emit("wx.onTouchStart($0)")>]
let onTouchStart (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("wx.onTouchMove($0)")>]
let onTouchMove (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("wx.onTouchEnd($0)")>]
let onTouchEnd (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("wx.onTouchCancel($0)")>]
let onTouchCancel (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("wx.offTouchStart($0)")>]
let offTouchStart (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("wx.offTouchMove($0)")>]
let offTouchMove (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("wx.offTouchEnd($0)")>]
let offTouchEnd (callback: TouchEvent -> unit) : unit = jsNative

[<Emit("wx.offTouchCancel($0)")>]
let offTouchCancel (callback: TouchEvent -> unit) : unit = jsNative

/// 小游戏环境的全局 requestAnimationFrame（等价于 GameGlobal.requestAnimationFrame）
[<Emit("requestAnimationFrame($0)")>]
let requestAnimationFrame (callback: float -> unit) : unit = jsNative

// ============================================================
// 音频：wx.createInnerAudioContext()
// ============================================================

/// wx.createInnerAudioContext() 返回的音频实例。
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

[<Emit("wx.createInnerAudioContext()")>]
let createInnerAudioContext () : InnerAudioContext = jsNative

// ============================================================
// 存储：wx.getStorageSync / setStorageSync / removeStorageSync / clearStorageSync
// ============================================================

[<Emit("wx.getStorageSync($0)")>]
let getStorageSync (key: string) : string = jsNative

[<Emit("wx.setStorageSync($0, $1)")>]
let setStorageSync (key: string) (value: string) : unit = jsNative

[<Emit("wx.removeStorageSync($0)")>]
let removeStorageSync (key: string) : unit = jsNative

[<Emit("wx.clearStorageSync()")>]
let clearStorageSync () : unit = jsNative

// ============================================================
// 振动：wx.vibrateShort / vibrateLong
// ============================================================

[<Emit("wx.vibrateShort({type:'medium'})")>]
let vibrateShort () : unit = jsNative

[<Emit("wx.vibrateLong()")>]
let vibrateLong () : unit = jsNative
