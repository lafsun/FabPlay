/// 资源加载器：把一批图片经平台抽象批量加载，加载完成后注册进 Canvas2D 图片注册表。
/// 设计要点：
/// - 加载与渲染解耦。CreateImage 返回的句柄在 IsLoaded=false 前就注册，渲染器每帧现读状态，
///   故图片到达时无需触发任何重绘信号 —— 游戏循环自然会在下一帧把它画出来。
/// - 单张失败不阻断整体：onProgress 汇报失败项，onComplete 始终被调用，调用方决定是否继续。
/// - 平台无关：自身不出现任何 window/document/tt/wx，全部经 IPlatformSurface.CreateImage。
module Fable.Elmish.Canvas2DAssets

open System
open Fable.Elmish.Canvas2DPlatform

/// 资源清单。当前仅含图片；后续可扩展音频等。
/// Images 每项为 (资源 key, 加载地址)。key 在整个游戏内唯一，DrawImage 用它引用图片。
type AssetManifest = {
    Images: (string * string) list
}

/// 加载进度。Loaded/Failed/Total 为计数；FailedKeys 列出失败的资源 key（用于日志 / 降级占位）。
type LoadProgress = {
    Loaded: int
    Failed: int
    Total: int
    FailedKeys: string list
}

/// 取当前平台实现：未注入时回退到内置浏览器实现（与 Canvas2D.fs 中的 plat() 保持一致）。
let inline private surface () =
    match tryCurrent () with
    | Some p -> p
    | None -> Fable.Elmish.Canvas2DBrowser.instance

/// 批量加载清单中的全部图片并注册到 Canvas2D 注册表。
/// onProgress 每完成一张（成功或失败）回调一次；onProgress 之后调用 onComplete。
/// 返回的 IDisposable 目前为空操作（预留：将来支持取消加载）。
let loadAll
    (manifest: AssetManifest)
    (onProgress: LoadProgress -> unit)
    (onComplete: LoadProgress -> unit)
    : IDisposable =

    let total = manifest.Images.Length
    if total = 0 then
        onProgress { Loaded = 0; Failed = 0; Total = 0; FailedKeys = [] }
        onComplete { Loaded = 0; Failed = 0; Total = 0; FailedKeys = [] }
        { new IDisposable with member _.Dispose() = () }
    else
        let mutable loaded = 0
        let mutable failed = 0
        let mutable failedKeys: string list = []
        let p = surface ()

        let report () =
            onProgress { Loaded = loaded; Failed = failed; Total = total; FailedKeys = failedKeys }

        let finish () =
            onComplete { Loaded = loaded; Failed = failed; Total = total; FailedKeys = failedKeys }

        for (key, src) in manifest.Images do
            // 立即创建并注册：句柄虽未就绪，但渲染器靠 IsLoaded 自行跳过，图片一到就画出来。
            // 成功回调不再触碰句柄 —— 同一对象的 IsLoaded 会自行翻为 true，渲染器下一帧自然画出。
            let img =
                p.CreateImage(
                    src,
                    (fun () ->
                        loaded <- loaded + 1
                        report ()
                        if loaded + failed >= total then finish ()),
                    (fun _err ->
                        failed <- failed + 1
                        failedKeys <- key :: failedKeys
                        report ()
                        if loaded + failed >= total then finish ())
                )
            Fable.Elmish.Canvas2D.registerImage key img

        { new IDisposable with member _.Dispose() = () }

// ============================================================
// AssetGroup — 资源分组与卸载
// ============================================================
// 场景切换时需要释放上一场景的图片以回收显存/内存。底层平台（浏览器 Image /
// 小游戏 createImage）没有统一的 Dispose 约定，因此「卸载」在引擎层等价于
// 把图片从 Canvas2D 全局注册表移除：引用断开后由 JS GC 回收，渲染器也不再绘制它。
//
// AssetGroup 只做一层「组名 -> 该组加载的 key 集合」的薄登记，不复制图片。
// 典型用法：每个场景一个 group，进入时 loadGroup，退出时 unloadGroup。

/// 资源组句柄。持有该组加载登记的全部 key。
type AssetGroup = {
    Name: string
    Keys: string list
}

/// 组名 -> 该组已登记 key 集合（仅记录通过 loadGroup 加载的项）
let mutable private _groups: Map<string, Set<string>> = Map.empty

/// 把一组 (key,src) 加载并注册，同时登记到名为 groupName 的资源组。
/// 语义与 loadAll 相同（立即注册、IsLoaded 驱动渲染、失败不阻断），额外返回 AssetGroup 句柄。
/// 同名组重复加载会把新 key 并入该组已登记集合。
let loadGroup
    (groupName: string)
    (images: (string * string) list)
    (onProgress: LoadProgress -> unit)
    (onComplete: LoadProgress -> unit)
    : AssetGroup * IDisposable =

    let keys = images |> List.map fst
    // 登记组内 key（与加载先后无关，先记账；卸载以登记集合为准）
    let merged =
        match Map.tryFind groupName _groups with
        | Some existing -> Set.union existing (Set.ofList keys)
        | None -> Set.ofList keys
    _groups <- Map.add groupName merged _groups

    let disposable =
        loadAll { Images = images } onProgress onComplete

    { Name = groupName; Keys = Set.toList merged }, disposable

/// 查询某资源组是否已登记（即曾通过 loadGroup 加载过）。
let isGroupLoaded (groupName: string) : bool =
    Map.containsKey groupName _groups

/// 取某资源组当前登记的 key 列表（未登记返回空列表）。
let groupKeys (groupName: string) : string list =
    Map.tryFind groupName _groups |> Option.map Set.toList |> Option.defaultValue []

/// 卸载单个资源组：把该组登记的 key 全部从 Canvas2D 图片注册表移除，并清除组登记。
/// 注意：若某 key 同时被其他组登记，它仍会被从全局注册表移除（注册表是全局唯一的）。
/// 需要跨组共享且长期存活的资源，请放入不卸载的「常驻组」或用 registerImage 单独管理。
let unloadGroup (groupName: string) : unit =
    match Map.tryFind groupName _groups with
    | None -> ()
    | Some keys ->
        for key in keys do
            Fable.Elmish.Canvas2D.unregisterImage key
        _groups <- Map.remove groupName _groups

/// 一次性卸载多个资源组（见 unloadGroup）。
let unloadGroups (groupNames: #seq<string>) : unit =
    for name in groupNames do
        unloadGroup name

/// 清除全部资源组登记（可选是否同时清空全局图片注册表）。
let clearGroups (alsoUnregisterImages: bool) : unit =
    if alsoUnregisterImages then
        for keys in _groups.Values do
            for key in keys do
                Fable.Elmish.Canvas2D.unregisterImage key
        Fable.Elmish.Canvas2D.clearImages ()
    _groups <- Map.empty
