// Inventory.fs
// Game 层：背包 + 装备槽。
//
// 纯 F#，Fable 可转译。物品 id 用 'itemId（通常是字符串/枚举），无需类层次。
//
// 背包 Inventory：固定槽位数组，每槽 (itemId * count)，支持可堆叠物品的
// 拾取（自动找同物品堆/空槽）、消耗、转移、按 id 查总数。
// 装备 Equipment：Map 槽位类型 -> itemId，支持装备/卸下，以及装备是否满足条件的 guard。
// 两者均不可变，所有操作返回新实例 + 操作结果。

module FabPlay.Elmish.Inventory

/// 背包中的一槽：物品 id + 堆叠数量。空槽为 None。
[<NoEquality; NoComparison>]
type Slot<'itemId when 'itemId: equality> = {
    ItemId: 'itemId
    Count: int
}

/// 背包（固定槽位）。
[<NoEquality; NoComparison>]
type Inventory<'itemId when 'itemId: equality> = {
    Slots: Slot<'itemId> option[]
    /// 每个物品 id 的最大堆叠数。
    MaxStack: int
}

/// 拾取/添加结果。
type AddResult =
    /// 全部放入。
    | AddedAll of added: int
    /// 部分放入（背包满），remainder 为剩余数量。
    | AddedPartial of added: int * remainder: int
    /// 一个都放不下。
    | InventoryFull

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Inventory =

    /// 创建一个 capacity 格、每格最多 maxStack 个的空背包。
    let create capacity maxStack : Inventory<'itemId> =
        { Slots = Array.zeroCreate (max 1 capacity); MaxStack = max 1 maxStack }

    /// 空槽位数。
    let freeSlots (inv: Inventory<'itemId>) =
        inv.Slots |> Array.sumBy (function None -> 1 | Some _ -> 0)

    /// 某物品在背包中的总数（跨槽累加）。
    let countOf itemId (inv: Inventory<'itemId>) =
        inv.Slots |> Array.sumBy (function
            | Some s when s.ItemId = itemId -> s.Count
            | _ -> 0)

    /// 是否含有至少 count 个某物品。
    let hasAtLeast itemId count (inv: Inventory<'itemId>) =
        countOf itemId inv >= count

    /// 第一个含某物品的槽位索引。
    let private findSlot itemId (inv: Inventory<'itemId>) =
        let mutable found = -1
        for i in 0 .. inv.Slots.Length - 1 do
            if found < 0 then
                match inv.Slots.[i] with
                | Some s when s.ItemId = itemId -> found <- i
                | _ -> ()
        found

    let private findEmpty (inv: Inventory<'itemId>) =
        let mutable found = -1
        for i in 0 .. inv.Slots.Length - 1 do
            if found < 0 && inv.Slots.[i].IsNone then found <- i
        found

    /// 放入 count 个物品：先填已有同 id 的堆，再填空槽。
    /// 返回 (新背包, 结果)。
    let add itemId count (inv: Inventory<'itemId>) : Inventory<'itemId> * AddResult =
        if count <= 0 then inv, AddedAll 0
        else
            let slots = Array.copy inv.Slots
            let mutable remaining = count
            // 1) 填已有堆
            for i in 0 .. slots.Length - 1 do
                if remaining > 0 then
                    match slots.[i] with
                    | Some s when s.ItemId = itemId && s.Count < inv.MaxStack ->
                        let canAdd = min remaining (inv.MaxStack - s.Count)
                        slots.[i] <- Some { s with Count = s.Count + canAdd }
                        remaining <- remaining - canAdd
                    | _ -> ()
            // 2) 填空槽
            for i in 0 .. slots.Length - 1 do
                if remaining > 0 && slots.[i].IsNone then
                    let canAdd = min remaining inv.MaxStack
                    slots.[i] <- Some { ItemId = itemId; Count = canAdd }
                    remaining <- remaining - canAdd
            let added = count - remaining
            let result =
                if remaining = 0 then AddedAll added
                elif added > 0 then AddedPartial (added, remaining)
                else InventoryFull
            { inv with Slots = slots }, result

    /// 移除（消耗）count 个某物品，从后往前拆堆。
    /// 返回 (新背包, 是否成功移除全部)。若总量不足则不改动并返回 false。
    let remove itemId count (inv: Inventory<'itemId>) : Inventory<'itemId> * bool =
        if count <= 0 then inv, true
        elif not (hasAtLeast itemId count inv) then inv, false
        else
            let slots = Array.copy inv.Slots
            let mutable remaining = count
            // 从最后一个匹配槽往前扣，便于先拆零散堆
            for i = slots.Length - 1 downto 0 do
                if remaining > 0 then
                    match slots.[i] with
                    | Some s when s.ItemId = itemId ->
                        let take = min remaining s.Count
                        let left = s.Count - take
                        remaining <- remaining - take
                        slots.[i] <- if left <= 0 then None else Some { s with Count = left }
                    | _ -> ()
            { inv with Slots = slots }, true

    /// 交换两个槽位。
    let swap i j (inv: Inventory<'itemId>) =
        if i < 0 || j < 0 || i >= inv.Slots.Length || j >= inv.Slots.Length then inv
        else
            let slots = Array.copy inv.Slots
            let tmp = slots.[i]
            slots.[i] <- slots.[j]
            slots.[j] <- tmp
            { inv with Slots = slots }

    /// 清空某槽位。
    let clearSlot i (inv: Inventory<'itemId>) =
        if i < 0 || i >= inv.Slots.Length then inv
        else
            let slots = Array.copy inv.Slots
            slots.[i] <- None
            { inv with Slots = slots }

    /// 全部清空。
    let clear (inv: Inventory<'itemId>) =
        { inv with Slots = Array.zeroCreate inv.Slots.Length }

    /// 槽位序列（含 None，供 UI 渲染）。
    let toSeq (inv: Inventory<'itemId>) = inv.Slots |> Array.toSeq

// ============================================================
// 装备
// ============================================================

/// 装备系统：按装备槽类型（如 "weapon"/"armor"）持有一个物品 id。
[<NoEquality; NoComparison>]
type Equipment<'slot, 'itemId when 'slot: comparison and 'itemId: equality> = {
    Equipped: Map<'slot, 'itemId>
    /// 装备守卫：(槽位, 物品) -> 是否允许装备（职业/等级/属性限制）。
    CanEquip: 'slot -> 'itemId -> bool
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Equipment =

    /// 创建空装备栏。canEquip 默认恒真。
    let create () : Equipment<'slot, 'itemId> =
        { Equipped = Map.empty; CanEquip = fun _ _ -> true }

    /// 设置装备条件守卫。
    let withGuard canEquip (eq: Equipment<'slot, 'itemId>) = { eq with CanEquip = canEquip }

    /// 某槽当前装备（若有）。
    let itemAt slot (eq: Equipment<'slot, 'itemId>) = Map.tryFind slot eq.Equipped

    /// 是否已装备某物品。
    let isEquipped itemId (eq: Equipment<'slot, 'itemId>) =
        eq.Equipped |> Map.exists (fun _ id -> id = itemId)

    /// 装备物品到槽位。返回 (新装备, 被换下的旧物品 option, 是否成功)。
    let equip slot itemId (eq: Equipment<'slot, 'itemId>) =
        if not (eq.CanEquip slot itemId) then eq, None, false
        else
            let prev = Map.tryFind slot eq.Equipped
            { eq with Equipped = Map.add slot itemId eq.Equipped }, prev, true

    /// 卸下某槽。返回 (新装备, 被卸下的物品 option)。
    let unequip slot (eq: Equipment<'slot, 'itemId>) =
        match Map.tryFind slot eq.Equipped with
        | None -> eq, None
        | Some it -> { eq with Equipped = Map.remove slot eq.Equipped }, Some it

    /// 全部卸下。
    let clear (eq: Equipment<'slot, 'itemId>) = { eq with Equipped = Map.empty }
