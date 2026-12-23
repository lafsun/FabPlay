/// 平台服务抽象：音频、存储、振动。
///
/// 与 IPlatformSurface 一样，引擎自身不直接触碰宿主 API；浏览器/微信/抖音各自提供实现，
/// 在 Program.run 之前调用 installServices 注入。未注入时回退到内置浏览器实现
/// （见文件末 BrowserServices），浏览器端用法零变化。
///
/// 设计取舍：
/// - 音频采用「一次创建、多次 play」的句柄模型，与小游戏 InnerAudioContext、浏览器 HTMLAudio 同构。
/// - 存储为同步 KV（字符串），对应 localStorage / setStorageSync；不引入异步以保持 Elmish update 简单。
/// - 振动为 fire-and-forget，不支持自定义波形（小游戏/移动端普遍只支持短振/长振两档）。
module Fable.Elmish.Canvas2DServices

open System
open Fable.Core

// ============================================================
// 音频
// ============================================================

/// 一个可播放的音频实例句柄。由 IAudioSystem.Create 返回，可重复 play / stop。
/// 浏览器底层为 HTMLAudioElement，小游戏为 InnerAudioContext —— 二者能力交集即本接口。
type IAudioHandle =
    /// 开始（或从头重新）播放。已在播放时重新开始。
    abstract Play: unit -> unit
    /// 停止播放并把播放位置归零。
    abstract Stop: unit -> unit
    /// 暂停播放（保留位置，再次 Play 从暂停处继续）。
    abstract Pause: unit -> unit
    /// 是否循环播放
    abstract Loop: bool with get, set
    /// 音量，范围 [0,1]
    abstract Volume: float with get, set
    /// 是否静音（独立于 Volume，不改变其值）
    abstract Muted: bool with get, set
    /// 播放结束时触发（Loop=true 时不触发）
    abstract OnEnded: (unit -> unit) with get, set
    /// 释放底层资源。Dispose 后句柄不可再用。
    abstract Dispose: unit -> unit

/// 音频系统：按资源地址创建音频句柄。
type IAudioSystem =
    /// 创建一个音频句柄并开始加载 src。autoplay 控制是否加载后自动播放
    /// （移动端/小游戏通常需在用户手势后播放，自动播放可能被宿主拦截）。
    abstract Create: src: string * ?autoplay: bool -> IAudioHandle
    /// 全局静音开关（影响所有由本系统创建的句柄）。
    abstract Muted: bool with get, set

// ============================================================
// 存储
// ============================================================

/// 同步键值存储。字符串值；调用方自行做 JSON 序列化。
/// 浏览器映射到 localStorage，小游戏映射到 wx/tt.setStorageSync。
type IStorage =
    /// 取键对应的值；不存在返回 None。
    abstract Get: key: string -> string option
    /// 写入键值（覆盖）。
    abstract Set: key: string * value: string -> unit
    /// 删除键；键不存在时无操作。
    abstract Remove: key: string -> unit
    /// 清空全部键值。
    abstract Clear: unit -> unit
    /// 是否存在某键。
    abstract ContainsKey: key: string -> bool

// ============================================================
// 振动
// ============================================================

/// 振动反馈。PC 浏览器多数无振动硬件，实现可为空操作。
type IVibration =
    /// 短振动（约 15~40ms，移动端）
    abstract Short: unit -> unit
    /// 长振动（约 400ms，移动端；部分浏览器不支持则回退短振）
    abstract Long: unit -> unit

// ============================================================
// 服务集合与注入
// ============================================================

/// 一组平台服务实现。游戏通常一次注入全部三项。
type PlatformServices = {
    Audio: IAudioSystem
    Storage: IStorage
    Vibration: IVibration
}

let mutable private _services: PlatformServices option = None

/// 注入平台服务实现。必须在 Program.run 之前调用。
let installServices (services: PlatformServices) = _services <- Some services

/// 当前已注入的服务；未注入时返回 None（调用方可回退到内置浏览器实现）。
let tryGetServices () : PlatformServices option = _services

// ============================================================
// 浏览器实现（核心包内唯一允许出现 DOM/window/navigator 的部分）
// ============================================================

/// 浏览器服务。未调用 installServices 时 Services.audio/storage/vibration 默认使用它。
module BrowserServices =

    // ---- 音频：HTMLAudioElement 包装 ----

    // 本模块仅在未注入平台服务时作为浏览器回退使用；小游戏必定通过 installServices
    // 注入自己的实现，不会走到 document.createElement。
    let private createAudioElement (src: string) : Browser.Types.HTMLAudioElement =
        Browser.Dom.document.createElement "audio" :?> Browser.Types.HTMLAudioElement

    type private BrowserAudio(src: string, autoplay: bool, onDispose: unit -> unit) =
        let el = createAudioElement src
        let mutable endedHandler: (unit -> unit) = ignore
        let mutable disposed = false
        do
            el.preload <- "auto"
            el.addEventListener ("ended", (fun _ -> endedHandler ()), false)
            if autoplay then
                el.setAttribute("autoplay", "autoplay")
                // 多数移动浏览器会拒绝无手势自动播放；忽略其 reject
                try el.play () |> ignore with _ -> ()

        interface IAudioHandle with
            member _.Play() =
                el.currentTime <- 0.0
                try el.play () |> ignore with _ -> ()
            member _.Stop() =
                el.pause ()
                el.currentTime <- 0.0
            member _.Pause() = el.pause ()
            member _.Loop
                with get () = el.loop
                and set v = el.loop <- v
            member _.Volume
                with get () = el.volume
                and set v = el.volume <- max 0.0 (min 1.0 v)
            member _.Muted
                with get () = el.muted
                and set v = el.muted <- v
            member _.OnEnded
                with get () = endedHandler
                and set v = endedHandler <- v
            member _.Dispose() =
                if not disposed then
                    disposed <- true
                    el.pause ()
                    el.removeAttribute "src"
                    try el.load () |> ignore with _ -> ()
                    onDispose ()

    type private BrowserAudioSystem() =
        let mutable globalMuted = false
        // 记录所有活动句柄，全局静音切换时一并应用
        let mutable handles: BrowserAudio list = []

        interface IAudioSystem with
            member _.Create(src, ?autoplay) =
                let mutable h: BrowserAudio option = None
                let onDispose () = handles <- List.filter (fun x -> not (System.Object.ReferenceEquals(x, h.Value))) handles
                let inst = BrowserAudio(src, defaultArg autoplay false, onDispose)
                h <- Some inst
                handles <- inst :: handles
                (inst :> IAudioHandle).Muted <- globalMuted
                inst :> IAudioHandle
            member _.Muted
                with get () = globalMuted
                and set v =
                    globalMuted <- v
                    for h in handles do
                        (h :> IAudioHandle).Muted <- v

    // ---- 存储：localStorage 包装 ----

    type private BrowserStorage() =
        let ls = Browser.Dom.window.localStorage
        interface IStorage with
            member _.Get(key) =
                let v = ls.getItem key
                if isNull v then None else Some v
            member _.Set(key, value) = ls.setItem(key, value)
            member _.Remove(key) = ls.removeItem key
            member _.Clear() = ls.clear ()
            member _.ContainsKey(key) =
                let v = ls.getItem key
                not (isNull v)

    // ---- 振动：navigator.vibrate（PC 上为空操作）----

    // 振动在 Fable.Browser.Dom 中类型不稳定，用 Emit 安全访问：
    // 仅当 navigator.vibrate 存在时调用，否则无操作。
    [<Emit("if(typeof navigator!=='undefined'&&navigator.vibrate){navigator.vibrate($0);}")>]
    let private vibrate (ms: int) : unit = jsNative

    type private VibrationImpl() =
        interface IVibration with
            member _.Short() = vibrate 20
            member _.Long() = vibrate 400

    /// 浏览器音频系统单例
    let audio: IAudioSystem = BrowserAudioSystem() :> IAudioSystem
    /// 浏览器存储单例
    let storage: IStorage = BrowserStorage() :> IStorage
    /// 浏览器振动单例
    let vibration: IVibration = VibrationImpl() :> IVibration

// ============================================================
// 服务访问器（定义在 BrowserServices 之后以满足 F# 顺序约束）
// ============================================================

/// 取当前音频系统；未注入时回退浏览器实现。
let audio () : IAudioSystem =
    match _services with Some s -> s.Audio | None -> BrowserServices.audio

/// 取当前存储；未注入时回退浏览器实现。
let storage () : IStorage =
    match _services with Some s -> s.Storage | None -> BrowserServices.storage

/// 取当前振动；未注入时回退浏览器实现。
let vibration () : IVibration =
    match _services with Some s -> s.Vibration | None -> BrowserServices.vibration
