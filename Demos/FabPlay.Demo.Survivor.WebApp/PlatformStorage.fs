/// 浏览器 localStorage 实现 Shared.IStorage（同步字符串 KV）。
module FabPlay.Demo.Survivor.WebApp.PlatformStorage

open Fable.Core
open FabPlay.Demo.Survivor.Shared

// 不依赖 Fable.Browser.Dom，直接用 Emit 调原生 localStorage，减少包依赖。

[<Emit("localStorage.getItem($0)")>]
let private getItem (key: string) : string = jsNative

[<Emit("localStorage.setItem($0, $1)")>]
let private setItem (key: string) (value: string) : unit = jsNative

[<Emit("localStorage.removeItem($0)")>]
let private removeItem (key: string) : unit = jsNative

/// 创建基于 localStorage 的 IStorage 实例。
let createLocalStorage () : IStorage =
    { new IStorage with
        member _.Get key =
            try
                let v = getItem key
                if isNull v || v = "" then None else Some v
            with _ -> None

        member _.Set (key, value) =
            try setItem key value with _ -> ()

        member _.Remove key =
            try removeItem key with _ -> ()

        member _.ContainsKey key =
            try
                let v = getItem key
                not (isNull v)
            with _ -> false
    }
