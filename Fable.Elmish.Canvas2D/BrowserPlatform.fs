/// 浏览器平台实现。核心包内**唯一**允许出现 window / document 的文件。
/// 未调用 Platform.install 时引擎默认使用此实现，故浏览器端用法零变化。
module Fable.Elmish.Canvas2DBrowser

open System
open Fable.Core
open Browser
open Browser.Types
open Fable.Elmish.Canvas2DPlatform

/// 取事件的第一个触点坐标：优先 touches（按下/移动中），否则 changedTouches（抬起）。
/// 返回 null 表示无触点。
[<Emit("(($0.touches && $0.touches.length > 0) ? $0.touches : $0.changedTouches)[0] || null")>]
let inline private firstTouch (e: Event) : MouseEvent = jsNative

/// 本批变化触点数量（浏览器 TouchEvent.changedTouches.length）。
[<Emit("($0.changedTouches ? $0.changedTouches.length : 0)")>]
let inline private changedCount (e: Event) : int = jsNative
/// 取本批变化的第 i 个触点（浏览器 TouchEvent.changedTouches.item(i)）。
[<Emit("$0.changedTouches.item($1)")>]
let inline private changedItem (e: Event) (i: int) : Browser.Types.Touch = jsNative

// ---------- 手柄（标准 Gamepad API）----------

/// 取 navigator.getGamepads() 原始数组（含 null 槽位）；不支持时返回空数组。
[<Emit("(typeof navigator!=='undefined'&&navigator.getGamepads)?(navigator.getGamepads()||[]):[]")>]
let inline private rawGamepads () : obj array = jsNative
[<Emit("($0.buttons||[]).length")>]
let inline private btnCount (g: obj) : int = jsNative
[<Emit("(($0.buttons||[])[$1]||{value:0}).value||0")>]
let inline private btnValue (g: obj) (i: int) : float = jsNative
[<Emit("($0.axes||[])")>]
let inline private axesOf (g: obj) : float array = jsNative
[<Emit("(($0.id!==undefined&&$0.id!==null)?''+$0.id:'')")>]
let inline private idOf (g: obj) : string = jsNative

/// 把一个原生 gamepad 对象归一化为 RawGamepad
let private toRawGamepad (g: obj) (idx: int) : RawGamepad =
    let n = btnCount g
    let values = Array.zeroCreate<float> n
    for i in 0 .. n - 1 do values[i] <- btnValue g i
    {
        Index = idx
        Id = idOf g
        ButtonValues = values
        Axes = axesOf g
    }

type private BrowserCanvas(canvas: HTMLCanvasElement) =
    let ctx = canvas.getContext_2d ()
    interface IPlatformCanvas with
        member _.Context = ctx
        member _.PixelW
            with get () = int canvas.width
            and set v = canvas.width <- float v
        member _.PixelH
            with get () = int canvas.height
            and set v = canvas.height <- float v
        member _.AsImageSource = box canvas

/// 浏览器图片实现：包装 HTMLImageElement，加载完成前 IsLoaded=false。
type private BrowserImage(img: HTMLImageElement) =
    interface IImage with
        member _.AsImageSource = box img
        member _.IsLoaded = img.complete && img.naturalWidth > 0.0
        member _.Width = int img.naturalWidth
        member _.Height = int img.naturalHeight

type private BrowserSurface() =
    let mutable main: HTMLCanvasElement option = None
    // getBoundingClientRect 会强制同步布局，故只在 resize / scroll 失效后读一次
    let mutable viewport = { Left = 0.0; Top = 0.0; CssW = 0.0; CssH = 0.0 }
    let mutable rectValid = false

    interface IPlatformSurface with
        member _.TryGetMain(canvasId) =
            match main with
            | Some c -> Some(BrowserCanvas c :> IPlatformCanvas)
            | None ->
                let el = document.getElementById canvasId
                if isNull el then None
                else
                    let c = el :?> HTMLCanvasElement
                    main <- Some c
                    let invalidate (_: Event) = rectValid <- false
                    window.addEventListener ("resize", invalidate, useCapture = false)
                    window.addEventListener ("scroll", invalidate, useCapture = true)
                    Some(BrowserCanvas c :> IPlatformCanvas)

        member _.ResetMainCanvas() =
            // 宿主卸载游戏会把 canvas 连同 DOM 一起移除；清掉缓存，下次 TryGetMain 重新解析新节点。
            // 旧节点上挂的 resize/scroll 监听随节点回收由浏览器 GC 处理，无需显式移除。
            main <- None
            rectValid <- false

        member _.CreateOffscreen(w, h) =
            let c = document.createElement "canvas" :?> HTMLCanvasElement
            c.width <- w
            c.height <- h
            BrowserCanvas c :> IPlatformCanvas

        member _.TryGetViewport() =
            match main with
            | None -> None
            | Some c ->
                if not rectValid then
                    let r = c.getBoundingClientRect ()
                    viewport <- { Left = r.left; Top = r.top; CssW = r.width; CssH = r.height }
                    rectValid <- true
                Some viewport

        member _.Dpr = window.devicePixelRatio

        member _.RequestFrame(callback) = window.requestAnimationFrame callback |> ignore

        member _.CreateImage(src, onLoad, onError) =
            let img = document.createElement "img" :?> HTMLImageElement
            // 加载状态先标记，确保 onLoad 由外部回调读取时 IsLoaded 为 true
            img.addEventListener ("load", (fun _ -> onLoad ()), false)
            img.addEventListener ("error", (fun _ -> onError ("图片加载失败: " + src)), false)
            img.src <- src
            BrowserImage img :> IImage

        member this.OnInput(canvasId, handler) =
            let self = this :> IPlatformSurface
            // 指针坐标相对画布左上角；视口未就绪时先尝试绑定主画布，仍不可用则丢弃该事件
            let coordsOf (clientX: float) (clientY: float) =
                if main.IsNone then self.TryGetMain canvasId |> ignore
                self.TryGetViewport() |> Option.map (fun v -> clientX - v.Left, clientY - v.Top)
            let mouseCoords (e: Event) =
                let me = e :?> MouseEvent
                coordsOf me.clientX me.clientY
            let touchCoords (e: Event) =
                let t = firstTouch e
                if isNull (box t) then None else coordsOf t.clientX t.clientY

            let onKeyDown (e: Event) =
                let ke = e :?> KeyboardEvent
                handler (RawKeyDown(ke.key, ke.ctrlKey || ke.metaKey, ke.preventDefault))
            let onKeyUp (e: Event) =
                let ke = e :?> KeyboardEvent
                handler (RawKeyUp ke.key)
            let onMove (e: Event) = mouseCoords e |> Option.iter (RawPointerMove >> handler)
            let onDown (e: Event) = mouseCoords e |> Option.iter (RawPointerDown >> handler)
            let onUp (e: Event) = mouseCoords e |> Option.iter (RawPointerUp >> handler)

            // 遍历本批变化的触点，逐个派发多指触控事件（坐标已相对画布左上角）
            let forEachChanged (e: Event) (make: float * float * float -> RawInput) =
                for i in 0 .. changedCount e - 1 do
                    let t = changedItem e i
                    coordsOf t.clientX t.clientY
                    |> Option.iter (fun (x, y) -> handler (make (t.identifier, x, y)))
            let onTouchMove (e: Event) =
                touchCoords e |> Option.iter (RawPointerMove >> handler)
                forEachChanged e RawTouchMove
            // 触摸按下先补一次移动：触摸没有 hover，指针位置需与按下点同步
            let onTouchStart (e: Event) =
                touchCoords e
                |> Option.iter (fun (x, y) ->
                    handler (RawPointerMove(x, y))
                    handler (RawPointerDown(x, y)))
                forEachChanged e RawTouchStart
            let onTouchEnd (e: Event) =
                touchCoords e |> Option.iter (RawPointerUp >> handler)
                forEachChanged e RawTouchEnd
            let onTouchCancel (e: Event) = forEachChanged e RawTouchCancel

            // 触摸不调用 preventDefault —— 交由 CSS touch-action 抑制手势
            window.addEventListener ("keydown", onKeyDown, useCapture = false)
            window.addEventListener ("keyup", onKeyUp, useCapture = false)
            window.addEventListener ("mousemove", onMove, useCapture = false)
            window.addEventListener ("mousedown", onDown, useCapture = false)
            window.addEventListener ("mouseup", onUp, useCapture = false)
            window.addEventListener ("touchstart", onTouchStart, useCapture = false)
            window.addEventListener ("touchmove", onTouchMove, useCapture = false)
            window.addEventListener ("touchend", onTouchEnd, useCapture = false)
            window.addEventListener ("touchcancel", onTouchCancel, useCapture = false)
            { new IDisposable with
                member _.Dispose() =
                    window.removeEventListener ("keydown", onKeyDown, useCapture = false)
                    window.removeEventListener ("keyup", onKeyUp, useCapture = false)
                    window.removeEventListener ("mousemove", onMove, useCapture = false)
                    window.removeEventListener ("mousedown", onDown, useCapture = false)
                    window.removeEventListener ("mouseup", onUp, useCapture = false)
                    window.removeEventListener ("touchstart", onTouchStart, useCapture = false)
                    window.removeEventListener ("touchmove", onTouchMove, useCapture = false)
                    window.removeEventListener ("touchend", onTouchEnd, useCapture = false)
                    window.removeEventListener ("touchcancel", onTouchCancel, useCapture = false) }

        member _.PollGamepads() =
            let pads = rawGamepads ()
            [| for i in 0 .. pads.Length - 1 do
                let g = pads[i]
                if not (isNull g) then
                    yield toRawGamepad g i |]

/// 浏览器平台单例（引擎的默认实现）
let instance: IPlatformSurface = BrowserSurface() :> IPlatformSurface

/// 释放默认浏览器实现缓存的主画布句柄（供引擎在未注入自定义平台时重置运行时状态调用）。
let resetMainCanvas () = instance.ResetMainCanvas ()
