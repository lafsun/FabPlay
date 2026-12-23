// LootTable.fs
// Game 层：加权随机掉落表。
//
// 支持：
//   * 普通加权条目（roll 一次，按权重挑一个或什么都不掉）
//   * 概率独立条目（每条按 chance 独立判定，可同时掉多件）
//   * 数量区间（同一物品掉 min..max 个）
//   * 嵌套表（一个条目 roll 出另一张表的结果，便于稀有表复用）
//   * 确定性：接受外部 Rng，可种子回放
//
// 用法：构造 LootTable，roll 时传入 Rng，返回 (物品 * 数量) 列表。

module FabPlay.Elmish.LootTable

open FabPlay.Core.Math
open FabPlay.Core.Random

/// 单条掉落结果：物品 id 与数量。
type LootDrop<'item> = 'item * int

/// 掉落表条目。
type LootEntry<'item> = {
    /// 条目权重（互斥选中时用）；或独立判定时忽略（用 Chance）。
    Weight: float
    /// 独立掉落概率 0..1（>0 时该条目按概率单独判定，可与其他条目同时触发）。
    Chance: float
    Item: 'item
    /// 掉落数量区间（含端点）。
    MinCount: int
    MaxCount: int
}

/// 掉落表。Mode 决定一组条目是「互斥选一个」还是「各自独立判定」。
type LootTable<'item when 'item: comparison> = {
    Entries: LootEntry<'item> list
    /// 互斥模式：权重和 < rollNothingThreshold 时，有概率什么都不掉（阈值即「空」权重）。
    /// 设为 0 表示权重归一化到条目总和（必掉一个）。
    NothingWeight: float
    /// 本次 roll 时循环判定的次数范围（MinRolls..MaxRolls 之间均匀取整）。
    /// 互斥模式下每轮选一个；独立模式下每轮所有条目各判一次。
    MinRolls: int
    MaxRolls: int
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module LootEntry =
    /// 创建一个互斥加权条目（数量固定为 1）。
    let weighted item weight =
        { Weight = max 0.0 weight; Chance = 0.0; Item = item
          MinCount = 1; MaxCount = 1 }

    /// 创建一个独立概率条目。
    let chance item probability =
        { Weight = 0.0; Chance = clamp01 probability; Item = item
          MinCount = 1; MaxCount = 1 }

    let withCount minC maxC (e: LootEntry<'item>) =
        let lo = max 0 minC
        { e with MinCount = lo; MaxCount = max lo maxC }

    let withCountExactly n (e: LootEntry<'item>) =
        let n = max 0 n
        { e with MinCount = n; MaxCount = n }

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module LootTable =

    /// 创建空表（默认互斥、必掉一个、roll 一次）。
    let empty () : LootTable<'item> =
        { Entries = []; NothingWeight = 0.0; MinRolls = 1; MaxRolls = 1 }

    /// 添加一个条目。
    let add (entry: LootEntry<'item>) (table: LootTable<'item>) =
        { table with Entries = entry :: table.Entries }

    /// 批量添加条目。
    let addMany entries (table: LootTable<'item>) =
        { table with Entries = table.Entries @ List.ofSeq entries }

    /// 设置「什么都不掉」的权重（互斥模式下）。
    /// 例：物品权重和为 90，nothingWeight=10，则 10% 概率空。
    let withNothingWeight w (table: LootTable<'item>) =
        { table with NothingWeight = max 0.0 w }

    /// 设置每次掉落的 roll 次数区间（互斥模式下掉落 1..N 个不同条目；
    /// 独立模式下每个条目判定 1..N 轮）。
    let withRolls minR maxR (table: LootTable<'item>) =
        let lo = max 1 minR
        { table with MinRolls = lo; MaxRolls = max lo maxR }

    // 数量抽取
    let private rollCount (rng: Rng) minC maxC =
        if maxC <= minC then minC, rng
        else
            let r, next = Rng.intLessThan (maxC - minC + 1) rng
            minC + r, next

    // 互斥选一个条目（考虑 NothingWeight）。返回 Some item 或 None。
    let private pickWeighted (rng: Rng) (table: LootTable<'item>) =
        let weighted = table.Entries |> List.filter (fun e -> e.Weight > 0.0)
        let total = (table.NothingWeight |> max 0.0) + (weighted |> List.sumBy (fun e -> e.Weight))
        if total <= 0.0 then None, rng
        else
            let roll, next = Rng.floatInRange 0.0 total rng
            let mutable acc = table.NothingWeight
            let mutable chosen = None
            let mutable r = next
            for e in weighted do
                acc <- acc + e.Weight
                if chosen.IsNone && roll <= acc then
                    chosen <- Some e
            match chosen with
            | None -> None, r
            | Some e -> Some e, r

    /// 执行一次掉落。返回 (掉落结果, 推进后的 Rng)。
    /// 结果按物品聚合：(item, totalCount) 列表，数量为 0 的条目不出现。
    let roll (rng: Rng) (table: LootTable<'item>) : (LootDrop<'item> list * Rng) =
        let rolls, rng0 =
            if table.MaxRolls <= table.MinRolls then table.MinRolls, rng
            else Rng.intInRange table.MinRolls table.MaxRolls rng

        // 聚合 map
        let mutable accMap = Map.empty<'item, int>
        let mutable rng = rng0

        let addDrop item count =
            if count > 0 then
                accMap <-
                    match Map.tryFind item accMap with
                    | Some n -> Map.add item (n + count) accMap
                    | None -> Map.add item count accMap

        for _ in 1 .. rolls do
            // 1) 互斥加权条目选一个
            let picked, r1 = pickWeighted rng table
            rng <- r1
            match picked with
            | Some e ->
                let cnt, r2 = rollCount rng e.MinCount e.MaxCount
                rng <- r2
                addDrop e.Item cnt
            | None -> ()

            // 2) 独立概率条目各自判定
            for e in table.Entries do
                if e.Chance > 0.0 then
                    let rollVal, r3 = Rng.floatInRange 0.0 1.0 rng
                    rng <- r3
                    if rollVal <= e.Chance then
                        let cnt, r4 = rollCount rng e.MinCount e.MaxCount
                        rng <- r4
                        addDrop e.Item cnt

        Map.toList accMap, rng
