// Cooldown.fs
// Game 层：技能 / 冷却系统。
//
// 纯 F#，零 JS 运行时依赖，Fable 可转译。
//
// 设计：把每个可触发能力抽象为一条带冷却的「技能」，用 Map 按 'id 管理。
// 触发成功会进入冷却并产出一个「已释放」事件；冷却中触发失败。
// 支持：充能层数（charges，可囤积多次释放）、施法前摇/持续时间、全局冷却 GCD、
// 资源消耗检查（由调用方注入 predicate）。
// 所有状态不可变，step 推进时间。

module FabPlay.Elmish.Cooldown

open FabPlay.Core
open FabPlay.Core.Math

/// 单个技能的配置。
[<NoEquality; NoComparison>]
type SkillDef = {
    /// 冷却时长（秒，每次释放后开始转）。
    Cooldown: float
    /// 最大充能层数（>=1）。为 1 即普通单次冷却；为 3 可连放 3 次再等。
    MaxCharges: int
    /// 施法前摇（秒）：release 后经过此时间才算真正施放并进入冷却。
    CastTime: float
    /// 该技能是否触发全局冷却 GCD。
    TriggersGcd: bool
    /// GCD 时长（若 TriggersGcd 为 true）。
    GcdDuration: float
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module SkillDef =

    /// 创建一个普通技能（单次、无前摇、不触发 GCD）。
    let create cooldown =
        { Cooldown = max 0.0 cooldown; MaxCharges = 1; CastTime = 0.0
          TriggersGcd = false; GcdDuration = 0.0 }

    let withCharges charges (d: SkillDef) =
        { d with MaxCharges = max 1 charges }

    let withCastTime t (d: SkillDef) =
        { d with CastTime = max 0.0 t }

    let withGcd duration (d: SkillDef) =
        { d with TriggersGcd = duration > 0.0; GcdDuration = max 0.0 duration }

/// 单个技能的运行态。
[<NoEquality; NoComparison>]
type SkillState = {
    /// 当前剩余冷却（秒，0 表示无冷却）。
    Remaining: float
    /// 当前充能层数（可立即释放的次数）。
    Charges: int
    /// 前摇剩余（秒，>0 表示正在施法）。
    CastingRemaining: float
}

/// 触发结果。
type TriggerResult =
    /// 触发成功，技能开始施法/释放。
    | Triggered
    /// 冷却中（含前摇中）。
    | OnCooldown
    /// 没有充能。
    | NoCharges
    /// 全局冷却未结束。
    | OnGlobalCooldown
    /// 被调用方 predicate 拒绝（如资源不足）。
    | RejectedByGuard

/// 冷却系统（不可变）。
[<NoEquality; NoComparison>]
type CooldownSystem<'id when 'id: comparison> = {
    Defs: Map<'id, SkillDef>
    States: Map<'id, SkillState>
    /// 全局冷却剩余。
    GcdRemaining: float
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module CooldownSystem =

    let empty : CooldownSystem<'id> =
        { Defs = Map.empty; States = Map.empty; GcdRemaining = 0.0 }

    /// 注册一个技能（初始满充能、无冷却）。
    let register skillId def (sys: CooldownSystem<'id>) =
        let state = { Remaining = 0.0; Charges = def.MaxCharges; CastingRemaining = 0.0 }
        { sys with Defs = Map.add skillId def sys.Defs; States = Map.add skillId state sys.States }

    let has skillId (sys: CooldownSystem<'id>) = Map.containsKey skillId sys.Defs

    /// 是否就绪（有充能、无前摇、无 GCD 冲突）。
    let isReady skillId (sys: CooldownSystem<'id>) =
        match Map.tryFind skillId sys.States, Map.tryFind skillId sys.Defs with
        | Some st, Some def ->
            st.CastingRemaining <= 0.0
            && st.Charges > 0
            && (not def.TriggersGcd || sys.GcdRemaining <= 0.0)
        | _ -> false

    /// 当前充能数。
    let charges skillId (sys: CooldownSystem<'id>) =
        match Map.tryFind skillId sys.States with
        | Some st -> st.Charges
        | None -> 0

    /// 冷却剩余（秒）。
    let remaining skillId (sys: CooldownSystem<'id>) =
        match Map.tryFind skillId sys.States with
        | Some st -> st.Remaining
        | None -> 0.0

    /// 冷却进度 0..1（1 = 已就绪）。
    let progress skillId (sys: CooldownSystem<'id>) =
        match Map.tryFind skillId sys.States, Map.tryFind skillId sys.Defs with
        | Some st, Some def when def.Cooldown > 0.0 ->
            1.0 - clamp01 (st.Remaining / def.Cooldown)
        | _ -> 1.0

    /// 全局冷却剩余。
    let gcdRemaining (sys: CooldownSystem<'id>) = sys.GcdRemaining

    /// 是否正在施法（前摇中）。
    let isCasting skillId (sys: CooldownSystem<'id>) =
        match Map.tryFind skillId sys.States with
        | Some st -> st.CastingRemaining > 0.0
        | None -> false

    /// 尝试触发技能。guard 在真正扣充能前调用，返回 false 则拒绝（不消耗）。
    /// 返回 (结果, 新系统, 是否「本帧完成施法」)。无前摇技能本帧即完成；有前摇的完成在 step 中。
    let tryTrigger (guard: 'id -> bool) skillId (sys: CooldownSystem<'id>)
                   : TriggerResult * CooldownSystem<'id> =
        match Map.tryFind skillId sys.Defs, Map.tryFind skillId sys.States with
        | None, _ -> RejectedByGuard, sys
        | _, None -> RejectedByGuard, sys
        | Some def, Some st ->
            if st.CastingRemaining > 0.0 then OnCooldown, sys
            elif st.Charges <= 0 then NoCharges, sys
            elif def.TriggersGcd && sys.GcdRemaining > 0.0 then OnGlobalCooldown, sys
            elif not (guard skillId) then RejectedByGuard, sys
            else
                // 扣一层充能
                let st = { st with Charges = st.Charges - 1 }
                let sys = { sys with States = Map.add skillId st sys.States }
                if def.CastTime <= 0.0 then
                    // 立即施放：进入冷却 + 可能触发 GCD
                    let st = { st with Remaining = def.Cooldown }
                    let gcd = if def.TriggersGcd then max sys.GcdRemaining def.GcdDuration else sys.GcdRemaining
                    Triggered, { sys with States = Map.add skillId st sys.States; GcdRemaining = gcd }
                else
                    // 进入前摇
                    let st = { st with CastingRemaining = def.CastTime }
                    Triggered, { sys with States = Map.add skillId st sys.States }

    /// 强制重置某技能（满充能、清冷却、断前摇）。
    let reset skillId (sys: CooldownSystem<'id>) =
        match Map.tryFind skillId sys.Defs, Map.tryFind skillId sys.States with
        | Some def, Some st ->
            let st = { st with Remaining = 0.0; Charges = def.MaxCharges; CastingRemaining = 0.0 }
            { sys with States = Map.add skillId st sys.States }
        | _ -> sys

    /// 重置所有技能。
    let resetAll (sys: CooldownSystem<'id>) =
        (sys, sys.Defs) ||> Map.fold (fun s id def ->
            let st = { Remaining = 0.0; Charges = def.MaxCharges; CastingRemaining = 0.0 }
            { s with States = Map.add id st s.States; GcdRemaining = 0.0 })

    /// 推进时间。返回 (新系统, 本帧「完成施法」的技能 id 列表) ——
    /// 有前摇的技能在此刻才真正施放，调用方应据此执行技能效果。
    let step (dt: float) (sys: CooldownSystem<'id>) : CooldownSystem<'id> * 'id list =
        let gcd = max 0.0 (sys.GcdRemaining - dt)
        let mutable casts: 'id list = []
        let states =
            (Map.empty, sys.States) ||> Map.fold (fun acc id st ->
                let def =
                    match Map.tryFind id sys.Defs with
                    | Some d -> d
                    | None -> SkillDef.create 0.0
                // 冷却恢复 + 充能
                let st =
                    if st.Remaining > 0.0 then
                        let rem = st.Remaining - dt
                        if rem <= 0.0 && st.Charges < def.MaxCharges then
                            { st with Remaining = 0.0; Charges = st.Charges + 1 }
                        else
                            { st with Remaining = max 0.0 rem }
                    else st
                // 前摇推进
                let st =
                    if st.CastingRemaining > 0.0 then
                        let cast = st.CastingRemaining - dt
                        if cast <= 0.0 then
                            // 前摇结束 -> 真正施放：进入冷却 + GCD
                            casts <- id :: casts
                            { st with CastingRemaining = 0.0; Remaining = def.Cooldown }
                        else { st with CastingRemaining = cast }
                    else st
                Map.add id st acc)
        // casts 是倒序累积的，反转回正序
        { sys with States = states; GcdRemaining = gcd }, List.rev casts
