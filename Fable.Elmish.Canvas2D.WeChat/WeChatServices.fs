/// 微信小游戏平台服务实现：把 IAudioSystem / IStorage / IVibration 映射到 wx.* API。
/// 在 Program.run 之前与 Platform.install 一起调用 installServices 注入。
module Fable.Elmish.Canvas2DWeChat.Services

open System
open Fable.Elmish.Canvas2DServices
open Fable.Elmish.Canvas2DWeChat

// ---- 音频 ----

type private WeChatAudio(ctx: Wx.InnerAudioContext) =
    let mutable endedHandler: (unit -> unit) = ignore
    let mutable globalMuted = false
    let mutable localMuted = false
    do
        ctx.onEnded(fun () -> endedHandler ())

    interface IAudioHandle with
        member _.Play() =
            // seek(0) 后 play 以实现「从头开始」语义
            ctx.seek 0.0
            ctx.play ()
        member _.Stop() = ctx.stop ()
        member _.Pause() = ctx.pause ()
        member _.Loop
            with get () = ctx.loop
            and set v = ctx.loop <- v
        member _.Volume
            with get () = ctx.volume
            and set v = ctx.volume <- max 0.0 (min 1.0 v)
        member _.Muted
            with get () = localMuted
            and set v =
                localMuted <- v
                ctx.muted <- localMuted || globalMuted
        member _.OnEnded
            with get () = endedHandler
            and set v = endedHandler <- v
        member _.Dispose() = ctx.destroy ()

    member _.SetGlobalMuted(v: bool) =
        globalMuted <- v
        ctx.muted <- localMuted || globalMuted

type private WeChatAudioSystem() =
    let mutable globalMuted = false
    let handles = ResizeArray<WeChatAudio>()

    interface IAudioSystem with
        member _.Create(src, ?autoplay) =
            let ctx = Wx.createInnerAudioContext ()
            ctx.src <- src
            ctx.autoplay <- defaultArg autoplay false
            let h = WeChatAudio(ctx)
            h.SetGlobalMuted globalMuted
            handles.Add h
            h :> IAudioHandle
        member _.Muted
            with get () = globalMuted
            and set v =
                globalMuted <- v
                for h in handles do h.SetGlobalMuted v

// ---- 存储 ----
// 微信 getStorageSync 在键不存在时返回空字符串 ""，以它作为「不存在」判据。

type private WeChatStorage() =
    interface IStorage with
        member _.Get(key) =
            let v = Wx.getStorageSync key
            if isNull v || v.Length = 0 then None else Some v
        member _.Set(key, value) = Wx.setStorageSync key value
        member _.Remove(key) = Wx.removeStorageSync key
        member _.Clear() = Wx.clearStorageSync ()
        member _.ContainsKey(key) =
            let v = Wx.getStorageSync key
            not (isNull v) && v.Length > 0

// ---- 振动 ----

type private WeChatVibration() =
    interface IVibration with
        member _.Short() = Wx.vibrateShort ()
        member _.Long() = Wx.vibrateLong ()

/// 微信小游戏平台服务单例
let instance: PlatformServices = {
    Audio = WeChatAudioSystem() :> IAudioSystem
    Storage = WeChatStorage() :> IStorage
    Vibration = WeChatVibration() :> IVibration
}

/// 注入微信平台服务实现。必须在 Program.run 之前调用。
let install () = installServices instance
