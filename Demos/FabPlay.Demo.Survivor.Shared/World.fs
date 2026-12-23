module FabPlay.Demo.Survivor.Shared.World

open FabPlay.Core.Math
open FabPlay.Core.Random
open FabPlay.Elmish
open FabPlay.Elmish.Waves
open FabPlay.Elmish.Cooldown
open FabPlay.Elmish.AudioBus
open FabPlay.Elmish.LootTable
open FabPlay.Elmish.Achievements
open FabPlay.Demo.Survivor.Shared

// ==================== 常量 ====================

let ViewW = 960.0
let ViewH = 600.0
let ArenaRadius = 900.0          // 玩家活动半径（圆形竞技场）
let SurvivalGoal = 120.0         // 存活秒数即胜利

// ==================== 玩家初始属性 ====================

let private basePlayerStats =
    Stats.create [
        "maxHp", 100.0
        "attack", 10.0
        "speed", 210.0
        "critChance", 0.10
        "critMult", 1.6
        "physicalResist", 0.0
    ]

let private makePlayer pos : Player = {
    Pos = pos
    Vel = Vec2.zero
    Stats = basePlayerStats
    Radius = 14.0
    Speed = 210.0
    FireInterval = 0.55
    FireTimer = 0.0
    Multishot = 1
    ProjSpeed = 520.0
    ProjDamage = 12.0
    ProjLife = 1.1
    Invuln = 0.0
    Facing = 0.0
}

// ==================== 敌人工厂 ====================

let private enemyDef kind =
    match kind with
    | Grunt -> 30.0, 95.0, 8.0, 13.0, "#e57373"
    | Fast  -> 16.0, 165.0, 7.0, 10.0, "#ffb74d"
    | Tank  -> 85.0, 55.0, 14.0, 20.0, "#ba68c8"

let private makeEnemy id pos kind : Enemy =
    let hp, spd, dmg, radius, _ = enemyDef kind
    let stats =
        Stats.create ["maxHp", hp; "physicalResist", 0.0]
        |> fun s -> { s with Hp = hp }
    { Id = id; Kind = kind; Pos = pos; Vel = Vec2.zero; Stats = stats
      Radius = radius; Speed = spd; ContactDamage = dmg
      AttackCooldown = 0.0; HitFlash = 0.0; Touch = false }

/// 在玩家视野外的竞技场边缘生成一只敌人。
let private spawnPosition (playerPos: Vec2) (rng: Rng) =
    let ang, r1 = Rng.floatInRange 0.0 twoPi rng
    let dist, r2 = Rng.floatInRange 360.0 520.0 r1
    let x = clamp (-ArenaRadius) ArenaRadius (playerPos.X + cos ang * dist)
    let y = clamp (-ArenaRadius) ArenaRadius (playerPos.Y + sin ang * dist)
    Vec2.create x y, r2

// ==================== 波次（随时间递增） ====================

let private buildWaves () : Wave<EnemyKind> list =
    // 无限波：每波准备 3 秒、生成若干组、清空后稍等进入下一波。
    let rec loop idx acc =
        if idx > 40 then List.rev acc
        else
            let tier = idx
            let gruntN = 4 + tier * 2
            let fastN = if idx >= 2 then 1 + tier / 2 else 0
            let tankN = if idx >= 4 then (tier - 3) / 3 else 0
            let groups = [
                SpawnGroup.create Grunt gruntN (max 0.35 (1.0 - float tier * 0.02)) 0.0
                if fastN > 0 then
                    SpawnGroup.create Fast fastN 0.7 1.5
                if tankN > 0 then
                    SpawnGroup.create Tank tankN 1.4 3.0
            ]
            let w =
                Wave.create idx groups
                |> Wave.withPrepTime (if idx = 0 then 1.5 else 2.5)
                |> Wave.withWaitForClear true
                |> Wave.withClearDelay 1.5
            loop (idx + 1) (w :: acc)
    loop 0 []

// ==================== 升级池 ====================

let private upgradesPool : Upgrade list = [
    { Id = "dmg"; Name = "攻击强化"; Desc = "子弹伤害 +5"
      Apply = fun p -> { p with ProjDamage = p.ProjDamage + 5.0 } }
    { Id = "rate"; Name = "急速射击"; Desc = "射击间隔 -12%"
      Apply = fun p -> { p with FireInterval = p.FireInterval * 0.88 } }
    { Id = "multi"; Name = "多重射击"; Desc = "额外 +1 发子弹"
      Apply = fun p -> { p with Multishot = p.Multishot + 1 } }
    { Id = "spd"; Name = "疾行"; Desc = "移动速度 +15%"
      Apply = fun p ->
          let s = p.Stats |> Stats.addModifier (Modifier.pctAdd "speed" 0.15 "upgrade")
          { p with Stats = s; Speed = Stats.get "speed" s } }
    { Id = "hp"; Name = "强健体魄"; Desc = "最大生命 +25 并回满"
      Apply = fun p ->
          let s = p.Stats |> Stats.addModifier (Modifier.flatAdd "maxHp" 25.0 "upgrade")
          let s = { s with Hp = Stats.get "maxHp" s }
          { p with Stats = s } }
    { Id = "proj"; Name = "弹道加速"; Desc = "子弹速度 +20%、射程延长"
      Apply = fun p -> { p with ProjSpeed = p.ProjSpeed * 1.2; ProjLife = p.ProjLife * 1.15 } }
    { Id = "crit"; Name = "锐利"; Desc = "暴击率 +10%"
      Apply = fun p ->
          { p with Stats = p.Stats |> Stats.addModifier (Modifier.pctAdd "critChance" 0.10 "upgrade") } }
]

/// 从升级池随机抽取 n 个不重复选项。
let private rollChoices n (rng: Rng) : Upgrade list * Rng =
    let shuffled, r2 = Rng.shuffle upgradesPool rng
    List.truncate n shuffled, r2

// ==================== 成就 ====================

let private buildAchievements () =
    AchievementSystem.empty
    |> AchievementSystem.register
        (AchievementDef.statAtLeast "first_blood" "初次击杀" "击杀 1 个敌人" "kills" 1.0)
    |> AchievementSystem.register
        (AchievementDef.statAtLeast "kills_50" "小有所成" "累计击杀 50 个敌人" "kills" 50.0)
    |> AchievementSystem.register
        (AchievementDef.statAtLeast "survivor" "幸存者" "存活达到 60 秒" "bestTime" 60.0)
    |> AchievementSystem.register
        (AchievementDef.statAtLeast "victor" "胜利者" "存活 120 秒通关" "wins" 1.0)

// ==================== 初始模型 ====================

let private mkModel (bestTime: float) (bestKills: int) : Model =
    let player = makePlayer Vec2.zero
    let cooldowns =
        CooldownSystem.empty
        |> CooldownSystem.register SkillId.Fire (SkillDef.create player.FireInterval)
    {
        Phase = Menu
        RunId = 0
        Rng = Rng.seed 20240825
        Player = player
        Enemies = Map.empty
        Gems = []
        Bullets = ProjectileSystem.empty 8.0
        NextEnemyId = 1
        NextBulletId = 1
        Waves = WaveSystem.create (buildWaves ())
        Cooldowns = cooldowns
        Camera = (FabPlay.Elmish.GameCamera.Camera2D.create ViewW ViewH)
                 |> FabPlay.Elmish.GameCamera.Camera2D.withZoom 1.0
        Audio = AudioBus.empty |> AudioBus.withSfxCooldown 0.03
        Achievements = buildAchievements ()
        Time = 0.0
        Kills = 0
        Level = 1
        Xp = 0
        XpNext = 5
        PendingChoices = []
        BestTime = bestTime
        BestKills = bestKills
    }

let initial (storage: IStorage) : Model =
    let bestTime =
        match storage.Get "survivor.bestTime" with
        | Some s -> match System.Double.TryParse s with true, v -> max 0.0 v | _ -> 0.0
        | None -> 0.0
    let bestKills =
        match storage.Get "survivor.bestKills" with
        | Some s -> match System.Int32.TryParse s with true, v -> max 0 v | _ -> 0
        | None -> 0
    mkModel bestTime bestKills

// ==================== 离散消息处理 ====================

let private startGame (m: Model) : Model =
    let player = makePlayer Vec2.zero
    let cooldowns =
        CooldownSystem.empty
        |> CooldownSystem.register SkillId.Fire (SkillDef.create player.FireInterval)
    let audio =
        m.Audio |> AudioBus.playSfx Sfx.Click
    { m with
        Phase = Playing
        RunId = m.RunId + 1
        Rng = Rng.fromClock ()
        Player = player
        Enemies = Map.empty
        Gems = []
        Bullets = ProjectileSystem.empty 8.0
        NextEnemyId = 1
        NextBulletId = 1
        Waves = WaveSystem.create (buildWaves ())
        Cooldowns = cooldowns
        Audio = audio
        Time = 0.0
        Kills = 0
        Level = 1
        Xp = 0
        XpNext = 5
        PendingChoices = []
        Achievements = m.Achievements |> AchievementSystem.setStat "kills" 0.0 }

let private applyUpgrade (m: Model) (choice: Upgrade) : Model =
    let p = choice.Apply m.Player
    // 射速变化同步到 CooldownSystem
    let cd =
        if m.Cooldowns |> CooldownSystem.has SkillId.Fire then
            let def = SkillDef.create p.FireInterval
            m.Cooldowns
            |> CooldownSystem.register SkillId.Fire def
            |> CooldownSystem.reset SkillId.Fire
        else m.Cooldowns
    { m with
        Phase = Playing
        Player = p
        Cooldowns = cd
        Audio = m.Audio |> AudioBus.playSfx Sfx.LevelUp }

let update (msg: Msg) (m: Model) : Model =
    match msg with
    | Start -> if m.Phase = Menu || m.Phase = GameOver || m.Phase = Victory then startGame m else m
    | Restart -> startGame m
    | ToMenu -> { (mkModel m.BestTime m.BestKills) with Achievements = m.Achievements }
    | Pause -> if m.Phase = Playing then { m with Phase = Paused } else m
    | Resume -> if m.Phase = Paused then { m with Phase = Playing } else m
    | ChooseUpgrade i ->
        if m.Phase = LevelUp && i >= 0 && i < m.PendingChoices.Length then
            applyUpgrade m m.PendingChoices.[i]
        else m

// ==================== 工具 ====================

let inline private rngFloat (rng: Rng) : float * Rng = Rng.next rng

/// 找最近敌人。
let private nearestEnemy (pos: Vec2) (enemies: Map<int, Enemy>) : Enemy option =
    enemies
    |> Map.toSeq
    |> Seq.map snd
    |> Seq.sortBy (fun e -> Vec2.distanceSquared pos e.Pos)
    |> Seq.tryHead

// ==================== 一帧推进 ====================

/// 每帧产生的视觉事件（供 Game 层接粒子/飘字/震屏）。
type FrameEvents = {
    Hits: (Vec2 * bool) list   // 命中位置 * 是否暴击
    Bursts: Vec2 list          // 死亡爆炸位置
    Pickups: Vec2 list         // 拾取经验位置
    Trauma: float              // 本帧累积震屏
    HitPause: float            // 本帧请求顿帧秒数
}

let private emptyEvents = { Hits = []; Bursts = []; Pickups = []; Trauma = 0.0; HitPause = 0.0 }

/// 推进一帧。dt 为已缩放的逻辑秒（顿帧后由调用方乘过 timeScale）。
let step (dt: float) (input: InputState) (m: Model) : Model * FrameEvents =
    if m.Phase <> Playing then m, emptyEvents
    elif dt <= 0.0 then m, emptyEvents
    else
        let ev = emptyEvents
        let mutable rng = m.Rng

        // ---------- 1. 玩家移动 ----------
        let moveVec =
            let v = Vec2.create input.MoveX input.MoveY
            if Vec2.lengthSquared v > 1.0 then Vec2.normalize v else v
        let p = m.Player
        let speed = Stats.get "speed" p.Stats
        let pVel = Vec2.scale (speed * dt) moveVec
        let pPos0 = Vec2.add p.Pos pVel
        // 限制在圆形竞技场内
        let pPos =
            if Vec2.length pPos0 > ArenaRadius then
                Vec2.scale ArenaRadius (Vec2.normalize pPos0)
            else pPos0

        // ---------- 2. 自动瞄准最近敌人 ----------
        let target = nearestEnemy pPos m.Enemies
        let aimDir, facing =
            match target with
            | Some t ->
                let d = Vec2.sub t.Pos pPos
                let n = if Vec2.lengthSquared d > 0.0001 then Vec2.normalize d else Vec2.unitX
                n, atan2 n.Y n.X
            | None ->
                // 无敌人时朝移动方向
                if Vec2.lengthSquared moveVec > 0.01 then
                    moveVec, atan2 moveVec.Y moveVec.X
                else Vec2.create (cos p.Facing) (sin p.Facing), p.Facing

        // ---------- 3. 射击冷却 ----------
        let cd0 = m.Cooldowns |> CooldownSystem.step dt |> fst
        let doFire = cd0 |> CooldownSystem.isReady SkillId.Fire
        let cd1, fired =
            if doFire && target.IsSome then
                match CooldownSystem.tryTrigger (fun _ -> true) SkillId.Fire cd0 with
                | Triggered, c -> c, true
                | _ -> cd0, false
            else cd0, false

        // 生成子弹（多重射击呈小角度扇形）
        let bullets0 = m.Bullets
        let mutable nextBid = m.NextBulletId
        let bullets1 =
            if fired then
                let count = max 1 p.Multishot
                let spread = 0.28
                let startAng = facing - spread * float (count - 1) / 2.0
                ((bullets0, 0), [0 .. count - 1])
                ||> List.fold (fun (sys, _) i ->
                    let a = startAng + spread * float i
                    let vel = Vec2.fromAngle a p.ProjSpeed
                    let proj =
                        Projectile.linear pPos vel 5.0 p.ProjLife p.ProjDamage
                        |> Projectile.withMaxRange (p.ProjSpeed * p.ProjLife)
                    let sys = sys |> ProjectileSystem.spawn nextBid proj
                    nextBid <- nextBid + 1
                    sys, 0)
                |> fst
            else bullets0
        let audioAfterFire = if fired then m.Audio |> AudioBus.playSfx Sfx.Shoot else m.Audio

        let player0 =
            { p with Pos = pPos; Vel = pVel; Facing = facing
                     FireTimer = 0.0
                     Invuln = max 0.0 (p.Invuln - dt) }

        // ---------- 4. 波次推进与敌人生成 ----------
        let waves0, spawnEvents, _waveDone = WaveSystem.step dt m.Waves
        let mutable enemies = m.Enemies
        let mutable nextEid = m.NextEnemyId
        for ev in spawnEvents do
            let pos, r2 = spawnPosition pPos rng
            rng <- r2
            let e = makeEnemy nextEid pos ev.Kind
            enemies <- Map.add nextEid e enemies
            nextEid <- nextEid + 1

        // ---------- 5. 敌人 AI：朝玩家移动 + 接触伤害 ----------
        let mutable events = ev
        let mutable player = player0
        let mutable audio = audioAfterFire

        let updatedEnemies =
            (enemies, enemies)
            ||> Map.fold (fun acc id e ->
                let toP = Vec2.sub player.Pos e.Pos
                let dist = Vec2.length toP
                let dir = if dist > 0.0001 then Vec2.scale (1.0 / dist) toP else Vec2.zero
                let newPos = Vec2.add e.Pos (Vec2.scale (e.Speed * dt) dir)
                let attackCd = max 0.0 (e.AttackCooldown - dt)
                let hitFlash = max 0.0 (e.HitFlash - dt)
                let touching = dist < e.Radius + player.Radius
                // 接触伤害
                let (e2, p2, rng2, ev2, audio2) =
                    if touching && attackCd <= 0.0 && player.Invuln <= 0.0 then
                        let rfloat, r2 = rngFloat rng
                        let info =
                            { (DamageInfo.physical e.ContactDamage) with
                                CritChance = 0.0; CanCrit = false }
                        let pstats, _res = Stats.takeDamage rfloat info player.Stats
                        let p' = { player with Stats = pstats; Invuln = 0.6 }
                        let audio' = audio |> AudioBus.playSfx Sfx.PlayerHurt
                        ( { e with AttackCooldown = 0.8; HitFlash = 0.0; Touch = true; Pos = newPos },
                          p', r2,
                          { events with Trauma = events.Trauma + 0.4; HitPause = max events.HitPause 0.06 },
                          audio' )
                    else
                        ( { e with AttackCooldown = attackCd; HitFlash = hitFlash; Touch = touching; Pos = newPos },
                          player, rng, events, audio )
                player <- p2
                rng <- rng2
                events <- ev2
                audio <- audio2
                Map.add id e2 acc)

        // ---------- 6. 子弹推进 + 命中敌人 ----------
        let tryHit pos radius (_proj: Projectile<float>) : int list =
            updatedEnemies
            |> Map.toSeq
            |> Seq.choose (fun (id, e) ->
                if Vec2.distance pos e.Pos <= e.Radius + radius then Some id else None)
            |> List.ofSeq

        let bullets2, hitEvents, expiredIds = ProjectileSystem.step dt tryHit bullets1

        // 对命中事件结算伤害
        let mutable enemies2 = updatedEnemies
        let mutable kills = m.Kills
        let mutable gems = m.Gems
        for hit in hitEvents do
            for eid in hit.HitIds do
                match Map.tryFind eid enemies2 with
                | Some e ->
                    let baseDmg = hit.Payload
                    let critChance = Stats.get "critChance" player.Stats
                    let critMult =
                        let v = Stats.get "critMult" player.Stats
                        if v <= 1.0 then 1.6 else v
                    let rfloat, r2 = rngFloat rng
                    rng <- r2
                    let isCrit = rfloat < critChance
                    let dmg = baseDmg * (if isCrit then critMult else 1.0)
                    let info = { (DamageInfo.physical dmg) with CanCrit = false }
                    let estat, _ = Stats.takeDamage 0.0 info e.Stats
                    let e' = { e with Stats = estat; HitFlash = 0.08 }
                    events <- { events with Hits = (hit.Position, isCrit) :: events.Hits
                                            Trauma = events.Trauma + (if isCrit then 0.25 else 0.1)
                                            HitPause = max events.HitPause (if isCrit then 0.05 else 0.0) }
                    if Stats.isDead estat then
                        enemies2 <- Map.remove eid enemies2
                        kills <- kills + 1
                        events <- { events with Bursts = e.Pos :: events.Bursts }
                        audio <- audio |> AudioBus.playSfx Sfx.EnemyDie
                        // 掉落经验宝石（LootTable 验证）
                        let table =
                            LootTable.empty ()
                            |> LootTable.add (LootEntry.weighted LootGem.Small 70.0)
                            |> LootTable.add (LootEntry.weighted LootGem.Medium 25.0)
                            |> LootTable.add (LootEntry.weighted LootGem.Large 5.0)
                            |> LootTable.withNothingWeight 0.0
                        let drops, r3 = LootTable.roll rng table
                        rng <- r3
                        for gem, count in drops do
                            for _ in 1 .. count do
                                let value =
                                    match gem with
                                    | LootGem.Small -> 1
                                    | LootGem.Medium -> 3
                                    | LootGem.Large -> 7
                                gems <- { Pos = e.Pos; Value = value; Radius = 6.0; Attracted = false } :: gems
                    else
                        enemies2 <- Map.add eid e' enemies2
                        audio <- audio |> AudioBus.playSfx Sfx.Hit
                | None -> ()

        // 到期子弹（已由 ProjectileSystem 内部移除，这里无需处理）
        ignore expiredIds

        // ---------- 7. 经验宝石磁吸与拾取 ----------
        let pickRadius = 22.0
        let magnetRadius = 110.0
        let (gemsAfter, pickedXp, pickupPositions) =
            (([], 0, []), gems)
            ||> List.fold (fun (remaining, xp, picks) g ->
                let dist = Vec2.distance g.Pos player.Pos
                let attracted = g.Attracted || dist < magnetRadius
                if dist < pickRadius then
                    (remaining, xp + g.Value, g.Pos :: picks)
                elif attracted then
                    let dir =
                        let d = Vec2.sub player.Pos g.Pos
                        if Vec2.lengthSquared d > 0.0001 then Vec2.normalize d else Vec2.zero
                    let np = Vec2.add g.Pos (Vec2.scale (360.0 * dt) dir)
                    ({ g with Pos = np; Attracted = true } :: remaining, xp, picks)
                else g :: remaining, xp, picks)
        if pickupPositions.Length > 0 then
            events <- { events with Pickups = pickupPositions @ events.Pickups }
            audio <- audio |> AudioBus.playSfx Sfx.Pickup

        // ---------- 8. 升级判定 ----------
        let mutable xp = m.Xp + pickedXp
        let mutable level = m.Level
        let mutable xpNext = m.XpNext
        let mutable choices = m.PendingChoices
        let mutable phase = m.Phase
        // 一次拾取可能连升多级
        while xp >= xpNext do
            xp <- xp - xpNext
            level <- level + 1
            xpNext <- int (float xpNext * 1.45) + 2
        // 仅在尚未处于升级选择界面时弹出一次选择
        if level > m.Level && phase = Playing then
            let c, r2 = rollChoices 3 rng
            rng <- r2
            choices <- c
            phase <- LevelUp

        // ---------- 9. 相机跟随 ----------
        let camera =
            m.Camera
            |> FabPlay.Elmish.GameCamera.Camera2D.withSmoothing 0.12
            |> FabPlay.Elmish.GameCamera.Camera2D.follow dt player.Pos

        // ---------- 10. 时间 / 胜负 ----------
        let time = m.Time + dt
        let (phase, audio) =
            if Stats.isDead player.Stats then
                GameOver, audio |> AudioBus.playSfx Sfx.Lose
            elif time >= SurvivalGoal then
                Victory, audio |> AudioBus.playSfx Sfx.Win
            else phase, audio

        // ---------- 11. 成就统计 ----------
        let ach0 =
            m.Achievements
            |> AchievementSystem.setStat "kills" (float kills)
            |> AchievementSystem.setStat "bestTime" (max m.BestTime time)
        let ach =
            if phase = Victory then ach0 |> AchievementSystem.setStat "wins" 1.0
            else ach0

        { m with
            Phase = phase
            Rng = rng
            Player = player
            Enemies = enemies2
            Gems = gemsAfter
            Bullets = bullets2
            NextEnemyId = nextEid
            NextBulletId = nextBid
            Waves = waves0
            Cooldowns = cd1
            Camera = camera
            Audio = audio |> AudioBus.step dt
            Achievements = ach
            Time = time
            Kills = kills
            Level = level
            Xp = xp
            XpNext = xpNext
            PendingChoices = choices
        },
        events
