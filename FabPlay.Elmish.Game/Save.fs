// Save.fs
// Game 层：存档槽封装。
//
// 纯 F#，Fable 可转译，对接 Fable.Elmish.Canvas2DServices.IStorage（同步字符串 KV，
// 浏览器映射 localStorage，小游戏映射 wx/tt.setStorageSync）。
//
// 设计：不依赖具体 JSON 库——调用方提供 encode: 'data -> string 与
// decode: string -> 'data option（用 Fable.Core JS.JSON 或 Thoth.Json 均可）。
// 每个槽位存在 "{prefix}.slot.{index}" 键，元信息塞在数据头行，列表查询无需解码全部数据。

module FabPlay.Elmish.Save

open Fable.Elmish.Canvas2DServices

/// 一个存档槽的元信息（不含数据本体，用于存档列表展示）。
[<NoEquality; NoComparison>]
type SlotInfo = {
    Index: int
    Label: string
    SavedAt: float
    Exists: bool
}

/// 存档系统配置。
[<NoEquality; NoComparison>]
type SaveConfig = {
    /// 存储键前缀（如 "shooter.save"），不同游戏用不同前缀隔离。
    Prefix: string
    /// 槽位数。
    SlotCount: int
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module SaveConfig =
    let create prefix slotCount =
        { Prefix = prefix; SlotCount = max 1 slotCount }

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module SaveSystem =

    let private slotKey prefix i = sprintf "%s.slot.%d" prefix i

    let private parseHeader (slot: int) (header: string) : SlotInfo =
        let parts = header.Split('|')
        if parts.Length >= 3 then
            let savedAt =
                match System.Double.TryParse parts.[2] with
                | true, v -> v
                | _ -> 0.0
            { Index = slot; Label = parts.[1]; SavedAt = savedAt; Exists = true }
        else { Index = slot; Label = ""; SavedAt = 0.0; Exists = true }

    let private readInfo (st: IStorage) prefix i : SlotInfo =
        let k = slotKey prefix i
        if st.ContainsKey k then
            // 数据格式："META|{label}|{savedAt}\n{payload}"，列表只需解析头行。
            let raw = st.Get k |> Option.defaultValue ""
            let nl = raw.IndexOf '\n'
            let header = if nl < 0 then raw else raw.Substring(0, nl)
            parseHeader i header
        else { Index = i; Label = ""; SavedAt = 0.0; Exists = false }

    // ---------- 注入存储后端的核心实现（先声明，供默认包装调用） ----------

    /// 指定存储后端列出所有槽位元信息（含空槽）。
    let listSlotsWith (st: IStorage) (config: SaveConfig) : SlotInfo list =
        [ for i in 0 .. config.SlotCount - 1 -> readInfo st config.Prefix i ]

    /// 指定存储后端判断某槽是否存在存档。
    let existsWith (st: IStorage) (config: SaveConfig) slot =
        slot >= 0 && slot < config.SlotCount && st.ContainsKey (slotKey config.Prefix slot)

    /// 指定存储后端写入存档。savedAtUnix 由调用方传入（如 JS.Date.now()）。
    /// label 是展示用名称；注意 label 中不要含 '|' 分隔符。
    let writeWith (st: IStorage) (config: SaveConfig) slot label (savedAtUnix: float)
                  (encode: 'data -> string) (data: 'data) : bool =
        if slot < 0 || slot >= config.SlotCount then false
        else
            let payload = encode data
            // 把元信息塞在数据头部第一行："META|{label}|{savedAt}\n{payload}"
            let header = sprintf "META|%s|%f" label savedAtUnix
            st.Set(slotKey config.Prefix slot, header + "\n" + payload)
            true

    /// 指定存储后端读取某槽存档。返回 (元信息 * 数据)；槽不存在或解码失败返回 None。
    let readWith (st: IStorage) (config: SaveConfig) slot (decode: string -> 'data option)
                 : (SlotInfo * 'data) option =
        if slot < 0 || slot >= config.SlotCount then None
        else
            match st.Get (slotKey config.Prefix slot) with
            | None -> None
            | Some raw ->
                let nl = raw.IndexOf '\n'
                if nl < 0 then None
                else
                    let header = raw.Substring(0, nl)
                    let payload = raw.Substring(nl + 1)
                    let info = parseHeader slot header
                    match decode payload with
                    | Some data -> Some (info, data)
                    | None -> None

    /// 指定存储后端删除某槽存档。
    let deleteWith (st: IStorage) (config: SaveConfig) slot =
        if slot >= 0 && slot < config.SlotCount then
            st.Remove (slotKey config.Prefix slot)

    /// 指定存储后端清空本前缀下的所有存档。
    let clearAllWith (st: IStorage) (config: SaveConfig) =
        for i in 0 .. config.SlotCount - 1 do
            st.Remove (slotKey config.Prefix i)

    // ---------- 默认存储后端（全局注入的 Services.storage） ----------

    /// 列出所有槽位元信息（含空槽）。
    let listSlots (config: SaveConfig) : SlotInfo list =
        listSlotsWith (storage ()) config

    /// 某槽是否存在存档。
    let exists (config: SaveConfig) slot =
        existsWith (storage ()) config slot

    /// 写入存档到指定槽。
    let write (config: SaveConfig) slot label (savedAtUnix: float)
              (encode: 'data -> string) (data: 'data) : bool =
        writeWith (storage ()) config slot label savedAtUnix encode data

    /// 读取某槽存档。返回 (元信息 * 数据)；槽不存在或解码失败返回 None。
    let read (config: SaveConfig) slot (decode: string -> 'data option)
             : (SlotInfo * 'data) option =
        readWith (storage ()) config slot decode

    /// 删除某槽存档。
    let delete (config: SaveConfig) slot =
        deleteWith (storage ()) config slot

    /// 清空本前缀下的所有存档。
    let clearAll (config: SaveConfig) =
        clearAllWith (storage ()) config
