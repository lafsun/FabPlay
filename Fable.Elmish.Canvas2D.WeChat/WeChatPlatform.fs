/// 微信小游戏平台实现。在 Program.run 之前调用 install 注入，引擎即改由 wx.* API 取得宿主能力。
module Fable.Elmish.Canvas2DWeChat.Platform

open System
open Browser.Types
open Fable.Elmish.Canvas2DPlatform
open Fable.Elmish.Canvas2DWeChat

type private WeChatCanvas(canvas: Wx.Canvas) =
    // 小游戏的 2D context API 与浏览器同构，故直接 unbox 成 CanvasRenderingContext2D
    // （Fable 中该类型标注会被完全擦除，不产生任何 DOM 依赖）
    let ctx = canvas.getContext "2d" |> unbox<CanvasRenderingContext2D>

    interface IPlatformCanvas with
        member _.Context = ctx
        member _.PixelW
            with get () = canvas.width
            and set v = canvas.width <- v
        member _.PixelH
            with get () = canvas.height
            and set v = canvas.height <- v
        member _.AsImageSource = box canvas

/// 微信小游戏图片实现。宿主图片对象无 complete 属性，用可变标记记录加载状态。
type private WeChatImage(img: Wx.Image) =
    let mutable loaded = false
    member _.MarkLoaded() = loaded <- true
    interface IImage with
        member _.AsImageSource = box img
        member _.IsLoaded = loaded
        member _.Width = int img.width
        member _.Height = int img.height

type private WeChatSurface() =
    // wx.createCanvas() 首次调用返回上屏画布，之后每次返回离屏画布，
    // 故上屏画布必须先于任何离屏画布创建。
    let mutable main: Wx.Canvas option = None

    let ensureMain () =
        match main with
        | Some c -> c
        | None ->
            let c = Wx.createCanvas ()
            main <- Some c
            c

    // 小游戏画布全屏且横竖屏由 game.json 固定，系统信息不会中途变化，只取一次
    let info = lazy (Wx.getSystemInfoSync ())

    interface IPlatformSurface with
        // canvasId 在小游戏无意义：宿主只有唯一的上屏画布
        member _.TryGetMain(_canvasId) = Some(WeChatCanvas(ensureMain ()) :> IPlatformCanvas)

        // 小游戏只有唯一上屏画布、不存在销毁重建，重置为空操作
        member _.ResetMainCanvas() = ()

        member _.CreateOffscreen(w, h) =
            ensureMain () |> ignore
            let c = Wx.createCanvas ()
            c.width <- w
            c.height <- h
            WeChatCanvas c :> IPlatformCanvas

        // 上屏画布铺满窗口，无偏移
        member _.TryGetViewport() =
            let i = info.Value
            Some { Left = 0.0; Top = 0.0; CssW = i.windowWidth; CssH = i.windowHeight }

        member _.Dpr = info.Value.pixelRatio

        member _.RequestFrame(callback) = Wx.requestAnimationFrame callback

        member _.CreateImage(src, onLoad, onError) =
            let img = Wx.createImage ()
            let wrapper = WeChatImage img
            img.onload <- fun () ->
                wrapper.MarkLoaded()
                onLoad ()
            img.onerror <- fun _ -> onError ("图片加载失败: " + src)
            img.src <- src
            wrapper :> IImage

        member this.OnInput(_canvasId, handler) =
            let self = this :> IPlatformSurface
            // 触点坐标以逻辑像素给出，相对视口左边沿；画布视口无偏移时即为画布内坐标
            let coordsOf (t: Wx.Touch) =
                self.TryGetViewport()
                |> Option.map (fun v -> t.clientX - v.Left, t.clientY - v.Top)
            // 优先 touches（按下 / 移动中），抬起与取消时 touches 为空，取 changedTouches
            let firstTouch (e: Wx.TouchEvent) =
                if e.touches.Length > 0 then Some e.touches[0]
                elif e.changedTouches.Length > 0 then Some e.changedTouches[0]
                else None
            let coords (e: Wx.TouchEvent) = firstTouch e |> Option.bind coordsOf

            // 遍历本批变化的触点，逐个派发多指触控事件
            let forEachChanged (e: Wx.TouchEvent) (make: float * float * float -> RawInput) =
                for t in e.changedTouches do
                    coordsOf t
                    |> Option.iter (fun (x, y) -> handler (make (t.identifier, x, y)))
            // 触摸按下先补一次移动：触摸没有 hover，指针位置需与按下点同步
            let onStart (e: Wx.TouchEvent) =
                coords e
                |> Option.iter (fun (x, y) ->
                    handler (RawPointerMove(x, y))
                    handler (RawPointerDown(x, y)))
                forEachChanged e RawTouchStart
            let onMove (e: Wx.TouchEvent) =
                coords e |> Option.iter (RawPointerMove >> handler)
                forEachChanged e RawTouchMove
            let onEnd (e: Wx.TouchEvent) =
                coords e |> Option.iter (RawPointerUp >> handler)
                forEachChanged e RawTouchEnd
            let onCancel (e: Wx.TouchEvent) = forEachChanged e RawTouchCancel

            // 小游戏无键盘事件，RawKeyDown / RawKeyUp 不派发
            Wx.onTouchStart onStart
            Wx.onTouchMove onMove
            Wx.onTouchEnd onEnd
            Wx.onTouchCancel onCancel
            { new IDisposable with
                member _.Dispose() =
                    Wx.offTouchStart onStart
                    Wx.offTouchMove onMove
                    Wx.offTouchEnd onEnd
                    Wx.offTouchCancel onCancel }

        // 微信小游戏无统一标准 Gamepad API，返回空（业务层据此判定不支持）
        member _.PollGamepads() = [||]

/// 微信小游戏平台单例
let instance: IPlatformSurface = WeChatSurface() :> IPlatformSurface

/// 注入微信平台实现。必须在 Program.run 之前调用。
let install () = Fable.Elmish.Canvas2DPlatform.install instance
