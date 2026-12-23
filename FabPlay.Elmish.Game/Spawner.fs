// Spawner.fs
// Game 层：刷怪管线——把 Waves（波次时间轴）与 Pool（实体对象池）串起来。
//
// 纯 F#，Fable 可转译。
//
// 职责：
//   * 持有 WaveSystem 与一个 Pool<'enemy>；
//   * 每帧 step 推进波次，把产出的 SpawnEvent 翻译成真正的池化实体（调用注入的 factory）；
//   * 统一回收实体（release）并把「本帧回收数」回报给 WaveSystem 以驱动清场判定；
//   * 对外暴露 pool 供业务层移动/渲染/伤害，但生杀经由 Spawner，保证计数一致。
//
// 这样业务代码只需：定义波次、提供 kind->enemy 工厂、每帧 step、遍历 pool 更新/渲染、
// 敌人死亡时调 release。

module FabPlay.Elmish.Spawner

open FabPlay.Core
open FabPlay.Elmish.Pool
open FabPlay.Elmish.Waves

/// 刷怪管线（不可变）。
[<NoEquality; NoComparison>]
type Spawner<'enemy, 'enemyKind when 'enemyKind: equality> = {
    Waves: WaveSystem<'enemyKind>
    Pool: Pool<'enemy>
    /// 工厂：根据敌人类型生成一个全新实体（池扩容/复用时调用）。
    Factory: 'enemyKind -> 'enemy
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Spawner =

    /// 创建刷怪器。initialPoolCap 为对象池初始容量。
    let create (initialPoolCap: int)
               (factory: 'enemyKind -> 'enemy)
               (waves: Wave<'enemyKind> list)
               : Spawner<'enemy, 'enemyKind> =
        { Waves = WaveSystem.create waves
          Pool = Pool.create (max 4 initialPoolCap)
          Factory = factory }

    /// 用已存在的 WaveSystem 创建（用于自定义起始状态）。
    let withWaveSystem waves (sp: Spawner<'enemy, 'enemyKind>) = { sp with Waves = waves }

    /// 当前波序号（1-based）。
    let currentWaveIndex (sp: Spawner<'enemy, 'enemyKind>) = WaveSystem.currentIndex sp.Waves

    /// 当前波次阶段。
    let phase (sp: Spawner<'enemy, 'enemyKind>) = WaveSystem.phase sp.Waves

    /// 当前波存活敌人数。
    let aliveCount (sp: Spawner<'enemy, 'enemyKind>) = WaveSystem.aliveInWave sp.Waves

    /// 准备阶段剩余时间。
    let prepRemaining (sp: Spawner<'enemy, 'enemyKind>) = WaveSystem.prepRemaining sp.Waves

    /// 对象池中的实体总数（含可能的非活跃槽，用 toSeq/values 取活跃实体）。
    let totalEntities (sp: Spawner<'enemy, 'enemyKind>) = Pool.count sp.Pool

    /// 活跃实体序列（带句柄）。
    let toSeq (sp: Spawner<'enemy, 'enemyKind>) = Pool.toSeq sp.Pool

    /// 更新某个实体（按句柄）。句柄失效则原样返回。
    let update (handle: Handle) (map: 'enemy -> 'enemy) (sp: Spawner<'enemy, 'enemyKind>) =
        { sp with Pool = Pool.update handle map sp.Pool }

    /// 回收一个实体（敌人死亡/离场时调用）。同时增加波次的清除计数。
    let release (handle: Handle) (sp: Spawner<'enemy, 'enemyKind>) =
        if Pool.isAlive handle sp.Pool then
            let pool = Pool.release handle sp.Pool
            let waves = WaveSystem.reportCleared 1 sp.Waves
            { sp with Pool = pool; Waves = waves }
        else sp

    /// 批量回收满足条件的实体（predicate 返回 true 的被回收）。
    /// 返回 (新刷怪器, 被回收的句柄数)。
    let releaseWhere (predicate: Handle -> 'enemy -> bool) (sp: Spawner<'enemy, 'enemyKind>) =
        let before = Pool.count sp.Pool
        let pool = Pool.releaseWhere predicate sp.Pool
        let released = before - Pool.count sp.Pool
        let waves = WaveSystem.reportCleared released sp.Waves
        { sp with Pool = pool; Waves = waves }, released

    /// 推进一帧。返回 (新刷怪器, 本帧新生实体的 (句柄*事件) 列表, 是否刚进入新波)。
    /// 业务层可遍历新生实体做初始化（如设置出生位置、属性）——事件里带 Kind 与计划时刻。
    let step (dt: float) (sp: Spawner<'enemy, 'enemyKind>)
             : Spawner<'enemy, 'enemyKind> * (Handle * SpawnEvent<'enemyKind>) list * bool =
        let waves, events, enteredNew = WaveSystem.step dt sp.Waves
        // 逐个生成实体（事件按时间升序）。
        ((sp, []), events) ||> List.fold (fun (s, acc) ev ->
            let factory = fun () -> s.Factory ev.Kind
            let pool, handle = Pool.spawn factory s.Pool
            { s with Pool = pool; Waves = waves }, (handle, ev) :: acc)
        |> fun (s, born) ->
            // 保留推进后的 waves（fold 中已写入同一 waves 引用）
            { s with Waves = waves }, List.rev born, enteredNew
