// Stats.fs
// Game 层：角色属性、修饰器、伤害管线与限时状态效果（buff/debuff/DOT）。
//
// 设计：
//   * 属性值 = base 累加 flat 修饰 → 乘 (1 + pctAdd) → 乘 product(mult)
//     这是 ARPG/roguelike 常见公式：固定加成先算，百分比加成相加后统一乘，独立乘区最后连乘。
//   * 修饰器可命名移除（装备来源），也可由状态效果托管（buff 结束自动撤销）。
//   * 状态效果有持续时间，可携带周期伤害/治疗（DOT/HOT）和属性修饰器；
//     同标签效果刷新持续时间而非叠加多份（可配置）。
//   * 伤害管线：DamageInfo 经抗性/暴击/吸收后产出 DamageResult，纯函数无副作用。

namespace FabPlay.Elmish

open FabPlay.Core.Math

/// 修饰器计算方式。
type ModifierOp =
    /// 固定加减（+10 攻击）
    | FlatAdd of float
    /// 百分比加算（+20% 生命，多个相加）
    | PercentAdd of float
    /// 独立乘区（*1.5 伤害，多个连乘）
    | PercentMult of float

/// 一个属性修饰器。Source 用于批量移除（如某件装备）。
[<NoEquality; NoComparison>]
type Modifier = {
    Key: string
    Op: ModifierOp
    Source: string
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Modifier =
    let flatAdd key value source = { Key = key; Op = FlatAdd value; Source = source }
    let pctAdd key pct source = { Key = key; Op = PercentAdd pct; Source = source }
    let pctMult key pct source = { Key = key; Op = PercentMult pct; Source = source }

/// 伤害类型（用于抗性区分）。
type DamageKind =
    | Physical
    | Fire
    | Ice
    | Lightning
    | Poison
    | True

/// 一次伤害输入。
[<NoEquality; NoComparison>]
type DamageInfo = {
    Amount: float
    Kind: DamageKind
    /// 是否可暴击（DOT 通常 false）。
    CanCrit: bool
    /// 暴击倍率（1.5 = 150%伤害）。
    CritMultiplier: float
    /// 暴击概率 0..1。
    CritChance: float
    /// 命中标签（供事件/状态免疫过滤）。
    Tags: int
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module DamageInfo =
    let physical amount =
        { Amount = amount; Kind = Physical; CanCrit = true
          CritMultiplier = 1.5; CritChance = 0.0; Tags = 0 }
    let dot amount kind =
        { Amount = amount; Kind = kind; CanCrit = false
          CritMultiplier = 1.0; CritChance = 0.0; Tags = 0 }
    let withCrit chance multiplier (d: DamageInfo) =
        { d with CanCrit = true; CritChance = clamp01 chance; CritMultiplier = max 1.0 multiplier }

/// 伤害结算结果。
[<NoEquality; NoComparison>]
type DamageResult = {
    /// 暴击后基础伤害（暴击倍率已乘）。
    Raw: float
    /// 实际扣血（抗性/吸收结算后，>=0）。
    Dealt: float
    /// 被吸收抵消的量。
    Absorbed: float
    IsCrit: bool
}

/// 一个限时状态效果（中毒/眩晕/力量增益等）。
[<NoEquality; NoComparison>]
type StatusEffect = {
    /// 唯一标签（同标签默认刷新而非叠加）。
    Tag: string
    /// 剩余时间（秒）。
    Remaining: float
    /// 周期触发间隔（秒）；<=0 表示无周期效果。
    TickInterval: float
    /// 距离下一次周期触发的时间。
    TickTimer: float
    /// 每周期造成的伤害（0 表示无）。
    TickDamage: float
    /// 每周期治疗量（0 表示无）。
    TickHeal: float
    TickDamageKind: DamageKind
    /// 生效期间常驻的属性修饰器（效果结束自动移除）。
    Modifiers: Modifier list
    /// 最大叠层；>1 时重复施加可叠加层数，层数会乘周期伤害与修饰器数值。
    MaxStacks: int
    Stacks: int
    /// 是否免疫同标签新效果（已有则不刷新）。
    Immutable: bool
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module StatusEffect =
    /// 创建一个简单的限时 buff/debuff。
    let create tag duration =
        { Tag = tag; Remaining = duration; TickInterval = 0.0; TickTimer = 0.0
          TickDamage = 0.0; TickHeal = 0.0; TickDamageKind = Physical
          Modifiers = []; MaxStacks = 1; Stacks = 1; Immutable = false }

    let withTick interval damage heal kind (e: StatusEffect) =
        { e with TickInterval = max 0.0 interval
                 TickTimer = max 0.0 interval
                 TickDamage = damage; TickHeal = heal; TickDamageKind = kind }
    let withModifiers mods (e: StatusEffect) = { e with Modifiers = mods }
    let withStackable maxStacks (e: StatusEffect) =
        { e with MaxStacks = max 1 maxStacks }
    let asImmutable (e: StatusEffect) = { e with Immutable = true }

/// 战斗属性集合 + 生命 + 状态效果。
[<NoEquality; NoComparison>]
type Stats = {
    /// 基础属性值（"hp"/"maxHp"/"attack"/"defense"/"speed"...）。
    Base: Map<string, float>
    /// 常驻修饰器（装备/天赋等，不随时间消失）。
    Modifiers: Modifier list
    /// 限时状态效果（按 Tag 索引）。
    Effects: Map<string, StatusEffect>
    /// 当前生命。
    Hp: float
    /// 伤害吸收护盾（先于生命消耗）。
    Shield: float
}

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Stats =

    /// 创建：base 中需提供 "maxHp"（用于初始化生命上限）。
    let create (baseAttrs: (string * float) list) =
        let baseMap = Map.ofList baseAttrs
        let maxHp = Map.tryFind "maxHp" baseMap |> Option.defaultValue 100.0
        { Base = baseMap; Modifiers = []; Effects = Map.empty
          Hp = maxHp; Shield = 0.0 }

    // ---------- 属性求值 ----------

    /// 收集某属性键的所有修饰器（常驻 + 各状态效果；叠层时修饰器数值乘层数）。
    let private modifiersFor key (stats: Stats) : ModifierOp list =
        let fromMods =
            stats.Modifiers
            |> List.choose (fun m -> if m.Key = key then Some m.Op else None)
        let fromEffects =
            stats.Effects
            |> Map.toSeq
            |> Seq.collect (fun (_tag, e) ->
                e.Modifiers
                |> List.choose (fun m ->
                    if m.Key = key then
                        match m.Op with
                        | FlatAdd v -> Some (FlatAdd (v * float e.Stacks))
                        | PercentAdd v -> Some (PercentAdd (v * float e.Stacks))
                        | PercentMult v -> Some (PercentMult (pown v e.Stacks))
                    else None))
            |> List.ofSeq
        fromMods @ fromEffects

    /// 计算某属性的最终值。
    let get key (stats: Stats) : float =
        let baseVal = Map.tryFind key stats.Base |> Option.defaultValue 0.0
        let ops = modifiersFor key stats
        let flat = ops |> List.sumBy (function FlatAdd v -> v | _ -> 0.0)
        let pctAdd = ops |> List.sumBy (function PercentAdd v -> v | _ -> 0.0)
        let mult = ops |> List.fold (fun acc op ->
            match op with PercentMult v -> acc * v | _ -> acc) 1.0
        (baseVal + flat) * (1.0 + pctAdd) * mult

    /// 当前最大生命（取 "maxHp" 最终值）。
    let maxHp (stats: Stats) = get "maxHp" stats

    // ---------- 常驻修饰器 ----------

    let addModifier (m: Modifier) (stats: Stats) =
        { stats with Modifiers = m :: stats.Modifiers }

    let removeModifiersBySource source (stats: Stats) =
        { stats with Modifiers = stats.Modifiers |> List.filter (fun m -> m.Source <> source) }

    // ---------- 生命/护盾 ----------

    /// 直接设置生命（夹到 [0, maxHp]）。
    let setHp hp (stats: Stats) =
        { stats with Hp = clamp 0.0 (maxHp stats) hp }

    /// 治疗（不超过上限）。返回 (新属性, 实际治疗量)。
    let heal amount (stats: Stats) =
        if amount <= 0.0 then stats, 0.0
        else
            let cap = maxHp stats
            let actual = min amount (cap - stats.Hp)
            { stats with Hp = stats.Hp + actual }, actual

    let addShield amount (stats: Stats) =
        if amount <= 0.0 then stats else { stats with Shield = stats.Shield + amount }

    /// 立即造成伤害（不走状态效果，直接结算抗性/暴击/护盾）。
    /// 返回 (新属性, 结算结果)。抗性取属性键 "{kind}Resist"（0..1 百分比减伤）。
    let takeDamage (rngNext: float) (info: DamageInfo) (stats: Stats) : Stats * DamageResult =
        let isCrit = info.CanCrit && rngNext < info.CritChance
        let critRaw = if isCrit then info.Amount * info.CritMultiplier else info.Amount
        let resistKey =
            match info.Kind with
            | Physical -> "physicalResist"
            | Fire -> "fireResist"
            | Ice -> "iceResist"
            | Lightning -> "lightningResist"
            | Poison -> "poisonResist"
            | True -> ""
        let resist =
            if resistKey = "" then 0.0
            else clamp01 (get resistKey stats)
        let afterResist = critRaw * (1.0 - resist)
        // 护盾吸收
        let absorbed = min stats.Shield afterResist
        let dealt = afterResist - absorbed
        let newShield = stats.Shield - absorbed
        let newHp = clamp 0.0 (maxHp stats) (stats.Hp - dealt)
        { stats with Hp = newHp; Shield = newShield },
        { Raw = critRaw; Dealt = dealt; Absorbed = absorbed; IsCrit = isCrit }

    let isDead (stats: Stats) = stats.Hp <= 0.0

    // ---------- 状态效果 ----------

    /// 施加状态效果。同标签：Immutable 则忽略；可叠加且未满层则 +1 层并刷新；否则只刷新持续时间。
    let applyEffect (effect: StatusEffect) (stats: Stats) =
        match Map.tryFind effect.Tag stats.Effects with
        | Some existing when existing.Immutable -> stats
        | Some existing ->
            let newStacks =
                if existing.Stacks < effect.MaxStacks then existing.Stacks + 1
                else existing.Stacks
            let refreshed =
                { existing with
                    Remaining = max existing.Remaining effect.Remaining
                    Stacks = newStacks
                    TickDamage = effect.TickDamage
                    TickHeal = effect.TickHeal
                    TickInterval = effect.TickInterval
                    TickDamageKind = effect.TickDamageKind
                    Modifiers = effect.Modifiers }
            { stats with Effects = Map.add effect.Tag refreshed stats.Effects }
        | None ->
            { stats with Effects = Map.add effect.Tag effect stats.Effects }

    /// 手动移除一个状态效果（净化/驱散）。
    let removeEffect tag (stats: Stats) =
        { stats with Effects = Map.remove tag stats.Effects }

    /// 推进所有状态效果。
    /// dt：逻辑间隔；rngNext：用于每次周期伤害的暴击判定（通常传 Rng.float）。
    /// 返回 (新属性, 本帧造成的伤害结算列表, 本帧治疗量合计, 到期被移除的效果标签列表)。
    /// 注意：本函数只推进时间与周期伤害；周期伤害产生的 DamageResult 已反映在返回的新属性 Hp 上。
    let step (dt: float) (rngNext: unit -> float) (stats: Stats) =
        let mutable cur = stats
        let tickResults = ResizeArray<DamageResult>()
        let mutable healTotal = 0.0
        let expired = ResizeArray<string>()

        let updated =
            cur.Effects
            |> Map.map (fun tag e ->
                let remaining = e.Remaining - dt
                if remaining <= 0.0 then
                    expired.Add tag
                    { e with Remaining = 0.0 }
                else
                    let tickTimer = e.TickTimer - dt
                    if e.TickInterval > 0.0 && tickTimer <= 0.0 then
                        // 周期触发
                        if e.TickDamage > 0.0 then
                            let info = { (DamageInfo.dot (e.TickDamage * float e.Stacks) e.TickDamageKind)
                                           with Tags = 0 }
                            let next, res = takeDamage (rngNext ()) info cur
                            cur <- next
                            tickResults.Add res
                        if e.TickHeal > 0.0 then
                            let next, healed = heal (e.TickHeal * float e.Stacks) cur
                            cur <- next
                            healTotal <- healTotal + healed
                        { e with Remaining = remaining
                                 TickTimer = e.TickInterval + tickTimer }
                    else
                        { e with Remaining = remaining; TickTimer = tickTimer })

        // 移除到期效果
        let afterExpire = (updated, expired) ||> Seq.fold (fun m tag -> Map.remove tag m)
        { cur with Effects = afterExpire },
        List.ofSeq tickResults, healTotal, List.ofSeq expired
