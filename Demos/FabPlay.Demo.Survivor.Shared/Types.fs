namespace FabPlay.Demo.Survivor.Shared

open FabPlay.Core.Math
open FabPlay.Core.Random
open FabPlay.Elmish
open FabPlay.Elmish.Waves
open FabPlay.Elmish.Cooldown
open FabPlay.Elmish.AudioBus

// ==================== 平台抽象 ====================

/// 持久化存储接口（Web=localStorage，小游戏=wx/tt.setStorageSync）。
/// Shared 只依赖此最小接口，不碰任何 DOM/JSON API，保证 Fable 兼容。
type IStorage =
    abstract member Get: key: string -> string option
    abstract member Set: key: string * value: string -> unit
    abstract member Remove: key: string -> unit
    abstract member ContainsKey: key: string -> bool

// ==================== 领域枚举 ====================

/// 敌人种类：决定血量/速度/伤害/外观颜色/掉落。
type EnemyKind =
    | Grunt   // 普通：中速中血
    | Fast    // 快速：高速低血
    | Tank    // 重装：低速厚血

/// 音效 id（Shared 产出，平台侧合成）。
type Sfx =
    | Shoot
    | Hit
    | EnemyDie
    | PlayerHurt
    | LevelUp
    | Pickup
    | Click
    | Win
    | Lose

/// 背景音乐 id（本 demo 无音频文件，仅作占位演示 AudioBus 通道）。
type Bgm = IdleBgm

/// 掉落物品质（喂给 LootTable 的 item 类型）。
type LootGem = Small | Medium | Large

/// 技能冷却键（喂给 CooldownSystem）。
type SkillId = Fire

/// 离散消息（按钮 / 升级选择）。
type Msg =
    | Start
    | Restart
    | ToMenu
    | Pause
    | Resume
    | ChooseUpgrade of index: int

// ==================== 实体 ====================

/// 玩家。战斗数值走 Stats（maxHp/attack/speed/crit）；
/// 等级成长衍生的投射物数量/射速等直接存字段。
type Player = {
    Pos: Vec2
    Vel: Vec2
    Stats: Stats
    Radius: float
    Speed: float            // 基础移速（也可由 Stats "speed" 覆盖）
    FireInterval: float     // 射击间隔秒
    FireTimer: float
    Multishot: int          // 每轮子弹数
    ProjSpeed: float
    ProjDamage: float
    ProjLife: float
    Invuln: float           // 受伤无敌帧
    Facing: float           // 朝向（最近敌人方向，弧度）
}

/// 敌人。
type Enemy = {
    Id: int
    Kind: EnemyKind
    Pos: Vec2
    Vel: Vec2
    Stats: Stats
    Radius: float
    Speed: float
    ContactDamage: float
    AttackCooldown: float   // 接触伤害冷却
    HitFlash: float         // 受击闪白计时
    Touch: bool             // 本帧是否接触玩家（供动画判定）
}

/// 经验宝石。
type Gem = {
    Pos: Vec2
    Value: int
    Radius: float
    Attracted: bool
}

/// 升级选项。
type Upgrade = {
    Id: string
    Name: string
    Desc: string
    Apply: Player -> Player
}

// ==================== 游戏模型 ====================

type Phase =
    | Menu
    | Playing
    | Paused
    | LevelUp       // 选择升级期间物理冻结
    | GameOver
    | Victory

/// 一帧的玩家输入（Game 层把引擎 Input 翻译为此结构）。
type InputState = {
    MoveX: float
    MoveY: float
}

/// 游戏全局状态。不可变：每帧 step 返回新实例。
type Model = {
    Phase: Phase
    RunId: int            // 局数标识：菜单为 0，每次开始新局（Start/Restart）递增；用于冻结态渲染缓存的键
    Rng: Rng

    // --- 玩家 / 敌人 / 宝石 / 子弹 ---
    Player: Player
    Enemies: Map<int, Enemy>
    Gems: Gem list
    Bullets: ProjectileSystem<int, float>   // payload = 基础伤害
    NextEnemyId: int
    NextBulletId: int

    // --- 框架子系统 ---
    Waves: WaveSystem<EnemyKind>
    Cooldowns: CooldownSystem<SkillId>
    Camera: FabPlay.Elmish.GameCamera.Camera2D
    Audio: AudioBus<Sfx, Bgm>
    Achievements: FabPlay.Elmish.Achievements.AchievementSystem

    // --- 局内进度 ---
    Time: float             // 已存活秒数
    Kills: int
    Level: int
    Xp: int
    XpNext: int
    PendingChoices: Upgrade list

    // --- 历史最佳（读档注入） ---
    BestTime: float
    BestKills: int
}
