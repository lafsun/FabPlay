module FabPlay.Elmish.Pool

// ============================================================
// Pool — 不可变对象池（高频实体复用）
// ============================================================
//
// 用途：子弹 / 敌人 / 特效 / 飘字等「频繁创建销毁、生命周期短」的实体，
// 用对象池复用槽位以减少 GC 压力。Fable 编译到 JS 后同样能降低分配抖动。
//
// 设计原则：
//   * 纯函数 + 不可变 —— Pool<'t> 是不可变值，直接放进 Elmish Model；
//     所有操作返回新池（内部用数组复制，容量通常数十到数百，成本可忽略）。
//   * 稳定句柄 —— spawn 返回一个不透明的 Handle，release/handle 时使用；
//     句柄带版本号，过期句柄（已被回收并重新分配的槽位）不会误操作新实体。
//   * 不强制初始化约定 —— 调用方在 spawn 时提供构造函数，在自己的逻辑里
//     决定"重置"状态；池只负责存储与复用槽位。
//
// 典型用法：
//   let pool0, h = Pool.spawn (fun () -> { x=0; y=0; ... }) Pool.empty
//   let pool1 = Pool.release h pool0
//   let active = Pool.toSeq pool1   // 只枚举存活实体

open System

/// 池中实体的稳定句柄。Slot 为槽位索引，Version 为复用代数（防止过期引用）。
[<Struct>]
type Handle =
    val Slot: int
    val Version: int
    new(slot, version) = { Slot = slot; Version = version }

/// 不可变对象池。用 Pool.empty / Pool.create 构造。
type Pool<'t> = {
    Items: 't[]
    Versions: int[]
    Alive: bool[]
    Free: int[]
}

[<RequireQualifiedAccess>]
module Pool =

    /// 空池（首次 spawn 时自动扩容）。
    let empty<'t> : Pool<'t> =
        { Items = [||]; Versions = [||]; Alive = [||]; Free = [||] }

    /// 预分配 capacity 个槽位的池（实体仍需 spawn 才会存活）。
    let create (capacity: int) : Pool<'t> =
        let n = max 0 capacity
        {
            Items = Array.zeroCreate n
            Versions = Array.zeroCreate n
            Alive = Array.zeroCreate n
            Free = [| 0 .. n - 1 |]
        }

    /// 当前存活实体数量。
    let count (pool: Pool<'t>) =
        let mutable c = 0
        for a in pool.Alive do if a then c <- c + 1
        c

    /// 池中总槽位数（含空闲）。
    let capacity (pool: Pool<'t>) = pool.Items.Length

    /// 判断句柄是否仍指向一个存活实体（版本匹配且槽位存活）。
    let isAlive (handle: Handle) (pool: Pool<'t>) =
        handle.Slot >= 0
        && handle.Slot < pool.Items.Length
        && pool.Alive.[handle.Slot]
        && pool.Versions.[handle.Slot] = handle.Version

    /// 取出某句柄对应的实体；句柄过期/不存在返回 None。
    let tryGet (handle: Handle) (pool: Pool<'t>) =
        if isAlive handle pool then Some pool.Items.[handle.Slot]
        else None

    /// 用初始化函数 factory 产生一个新实体，复用空闲槽位或扩容。
    /// 返回 (新池, 句柄)。
    let spawn (factory: unit -> 't) (pool: Pool<'t>) =
        if pool.Free.Length > 0 then
            // 复用空闲槽位（取末尾，O(1)）
            let idx = pool.Free.[pool.Free.Length - 1]
            let items = Array.copy pool.Items
            let versions = Array.copy pool.Versions
            let alive = Array.copy pool.Alive
            items.[idx] <- factory ()
            versions.[idx] <- versions.[idx] + 1
            alive.[idx] <- true
            let free = pool.Free.[0 .. pool.Free.Length - 2]
            { Items = items; Versions = versions; Alive = alive; Free = free },
            Handle(idx, versions.[idx])
        else
            // 扩容：容量翻倍（至少 4）
            let oldN = pool.Items.Length
            let newN = max 4 (oldN * 2)
            let items = Array.zeroCreate newN
            let versions = Array.zeroCreate newN
            let alive = Array.zeroCreate newN
            Array.blit pool.Items 0 items 0 oldN
            Array.blit pool.Versions 0 versions 0 oldN
            Array.blit pool.Alive 0 alive 0 oldN
            let idx = oldN
            items.[idx] <- factory ()
            versions.[idx] <- 1
            alive.[idx] <- true
            // 新增的其余槽位进入空闲列表
            let free = [| oldN + 1 .. newN - 1 |]
            { Items = items; Versions = versions; Alive = alive; Free = free },
            Handle(idx, 1)

    /// 批量生成 count 个实体。
    let spawnMany (count: int) (factory: unit -> 't) (pool: Pool<'t>) =
        ((pool, []), seq { 1 .. count })
        ||> Seq.fold (fun (p, handles) _ ->
            let p2, h = spawn factory p
            p2, h :: handles)

    /// 回收句柄对应的实体（过期句柄无操作）。返回新池。
    let release (handle: Handle) (pool: Pool<'t>) =
        if not (isAlive handle pool) then pool
        else
            let items = Array.copy pool.Items
            let alive = Array.copy pool.Alive
            // 清空引用，帮助 GC（值类型则赋零值）
            items.[handle.Slot] <- Unchecked.defaultof<'t>
            alive.[handle.Slot] <- false
            let free = Array.append pool.Free [| handle.Slot |]
            { pool with Items = items; Alive = alive; Free = free }

    /// 回收所有存活实体。
    let clear (pool: Pool<'t>) =
        let n = pool.Items.Length
        let items = Array.zeroCreate n
        let alive = Array.zeroCreate n
        { Items = items; Versions = Array.copy pool.Versions; Alive = alive; Free = [| 0 .. n - 1 |] }

    /// 更新某句柄指向的实体（map 接收当前实体返回新实体）。
    /// 过期句柄时返回原池。
    let update (handle: Handle) (map: 't -> 't) (pool: Pool<'t>) =
        if not (isAlive handle pool) then pool
        else
            let items = Array.copy pool.Items
            items.[handle.Slot] <- map items.[handle.Slot]
            { pool with Items = items }

    /// 枚举所有存活实体（句柄 + 实体），用于逐帧推进与渲染。
    let toSeq (pool: Pool<'t>) =
        seq {
            for i in 0 .. pool.Items.Length - 1 do
                if pool.Alive.[i] then
                    yield Handle(i, pool.Versions.[i]), pool.Items.[i]
        }

    /// 只枚举存活实体（不带句柄）。
    let values (pool: Pool<'t>) =
        seq {
            for i in 0 .. pool.Items.Length - 1 do
                if pool.Alive.[i] then yield pool.Items.[i]
        }

    /// 对所有存活实体做一次映射，返回新池（常用于每帧统一更新位置/寿命）。
    let map (f: Handle -> 't -> 't) (pool: Pool<'t>) =
        if count pool = 0 then pool
        else
            let items = Array.copy pool.Items
            for i in 0 .. items.Length - 1 do
                if pool.Alive.[i] then
                    items.[i] <- f (Handle(i, pool.Versions.[i])) pool.Items.[i]
            { pool with Items = items }

    /// 回收所有满足 predicate 的存活实体。
    let releaseWhere (predicate: Handle -> 't -> bool) (pool: Pool<'t>) =
        let items = Array.copy pool.Items
        let alive = Array.copy pool.Alive
        let freed = ResizeArray<int>()
        for i in 0 .. pool.Items.Length - 1 do
            if alive.[i] && predicate (Handle(i, pool.Versions.[i])) items.[i] then
                items.[i] <- Unchecked.defaultof<'t>
                alive.[i] <- false
                freed.Add i
        if freed.Count = 0 then pool
        else
            let free = Array.append pool.Free (freed.ToArray())
            { Items = items; Versions = Array.copy pool.Versions; Alive = alive; Free = free }
