module FabPlay.Elmish.Game

open Elmish
open Browser.Types
open Fable.Elmish.Canvas2D

// ============================================================
// Input — 每帧输入快照
// ============================================================

/// 一个活动触点（多指触控）。Id 为平台触点标识，坐标为逻辑坐标。
type TouchPoint = {
    Id: float
    X: float
    Y: float
}

/// 标准游戏手柄按钮（W3C Standard Gamepad 排布）。
/// 索引即浏览器 gamepad.buttons 的位置；扳机 L2/R2 同时也是模拟轴（见 ButtonValue）。
type GpButton =
    | A = 0 | B = 1 | X = 2 | Y = 3
    | L1 = 4 | R1 = 5 | L2 = 6 | R2 = 7
    | Select = 8 | Start = 9 | L3 = 10 | R3 = 11
    | DPadUp = 12 | DPadDown = 13 | DPadLeft = 14 | DPadRight = 15
    | Home = 16

/// 摇杆轴索引：0=左摇杆X 1=左摇杆Y 2=右摇杆X 3=右摇杆Y。
type GpAxis =
    | LeftX = 0 | LeftY = 1 | RightX = 2 | RightY = 3

/// 一帧的一个手柄快照。
/// Down/Pressed/Released 为标准按钮（数字判定，阈值 0.5）；
/// Values 为原始 0..1 压力（读扳机模拟量用）；Axes 为 -1..1 摇杆量。
type Gamepad = {
    Index: int
    Id: string
    Down: Set<GpButton>
    Pressed: Set<GpButton>
    Released: Set<GpButton>
    Values: float array
    Axes: float array
}
    with
        member this.IsDown(btn: GpButton) = this.Down.Contains btn
        member this.JustPressed(btn: GpButton) = this.Pressed.Contains btn
        member this.JustReleased(btn: GpButton) = this.Released.Contains btn
        /// 按钮 0..1 压力值（越界返回 0）
        member this.ButtonValue(btn: GpButton) =
            let i = int btn
            if i >= 0 && i < this.Values.Length then this.Values[i] else 0.0
        /// 摇杆轴 -1..1（越界返回 0）。可指定 deadZone 剔除漂移。
        member this.Axis(axis: GpAxis, ?deadZone: float) =
            let dz = defaultArg deadZone 0.0
            let i = int axis
            let v = if i >= 0 && i < this.Axes.Length then this.Axes[i] else 0.0
            if abs v < dz then 0.0 else v

/// 所有标准按钮（静态缓存，避免每帧 Enum.GetValues 产生分配）
let private gpButtons: GpButton[] = System.Enum.GetValues(typeof<GpButton>) :?> GpButton[]

/// 把 RawGamepad 的按钮值数组转为当前按住的标准按钮集合
let private buttonsDown (values: float array) (threshold: float) : Set<GpButton> =
    (Set.empty, gpButtons)
    ||> Array.fold (fun acc b ->
        let i = int b
        if i >= 0 && i < values.Length && values[i] >= threshold then Set.add b acc else acc)

/// 一帧的输入状态。
/// 键名统一小写（浏览器 KeyboardEvent.key 的小写形式，如 "arrowleft" / "escape" / " "）。
/// Pressed / Released / PointerPressed / PointerReleased / TouchesStarted / TouchesEnded 是**瞬时**集合：
/// 引擎在每帧 Step 之后自动清空，游戏层无需手动重置（结构上消除"漏清导致重复触发"的 bug）。
type Input =
    {
        /// 当前按住的键
        Down: Set<string>
        /// 本帧内新按下的键（不含浏览器自动重复）
        Pressed: Set<string>
        /// 本帧内释放的键
        Released: Set<string>
        /// 指针位置（已换算为逻辑坐标）
        PointerX: float
        PointerY: float
        /// 指针是否按住
        PointerDown: bool
        /// 本帧内按下 / 抬起
        PointerPressed: bool
        PointerReleased: bool
        /// 当前所有按住的触点（不含本帧抬起的），含首点
        Touches: TouchPoint list
        /// 本帧内新按下的触点
        TouchesStarted: TouchPoint list
        /// 本帧内抬起 / 取消的触点
        TouchesEnded: TouchPoint list
        /// 本帧连接的手柄（浏览器标准 Gamepad API；不支持平台为空列表）
        Gamepads: Gamepad list
    }

    member this.IsDown(key: string) = this.Down.Contains(key.ToLowerInvariant())
    member this.JustPressed(key: string) = this.Pressed.Contains(key.ToLowerInvariant())
    member this.JustReleased(key: string) = this.Released.Contains(key.ToLowerInvariant())
    /// 取某触点 id 的当前位置；不存在返回 None。
    member this.Touch(id: float) =
        this.Touches |> List.tryFind (fun t -> t.Id = id)
    /// 取某索引的手柄；未连接返回 None。
    member this.Gamepad(index: int) =
        this.Gamepads |> List.tryFind (fun g -> g.Index = index)

/// 一帧的时间 + 输入信息
type Frame =
    {
        /// 距上一帧的秒数（已由订阅层限幅）
        Delta: float
        /// 自启动累计秒数
        Time: float
        Input: Input
    }

// ============================================================
// Config
// ============================================================

/// 游戏配置。引擎负责：主循环、输入聚合、letterbox 变换、坐标换算、DSL diff 渲染、按钮命中派发。
/// 游戏负责：model 与 Step / Update / View 三个纯函数。
type GameConfig<'model, 'msg> =
    {
        /// index.html 中 <canvas> 的 id
        CanvasId: string
        /// 逻辑分辨率（引擎按此做等比居中缩放，即 letterbox / contain 适配）
        LogicalWidth: float
        LogicalHeight: float
        /// 画布外的信箱区底色
        Background: string
        /// 有效缩放（dpr × letterbox 缩放）上限，超出部分只是白烧像素带宽。
        /// None = 不钳制；纯色块 / 圆形 / 大字画风建议 Some 2.0。详见 Canvas2DDiffConfig.MaxRenderScale。
        MaxRenderScale: float option
        Init: unit -> 'model * Cmd<'msg>
        /// 每帧调用（连续状态推进）
        Step: Frame -> 'model -> 'model * Cmd<'msg>
        /// 离散消息（按钮点击 / Cmd 回派）
        Update: 'msg -> 'model -> 'model * Cmd<'msg>
        /// 声明式视图：返回图层列表 + 按钮命中区（ctx 仅用于 measureText 布局）
        View: CanvasRenderingContext2D -> 'model -> Layer list * ButtonDef<'msg> list
    }

/// 等比居中（信箱）变换：逻辑分辨率 → 画布 CSS 像素
let letterbox (logicalW: float) (logicalH: float) (canvasW: float) (canvasH: float) : ViewTransform =
    let scale = min (canvasW / logicalW) (canvasH / logicalH)
    let scaledW = logicalW * scale
    let scaledH = logicalH * scale
    {
        Scale = scale
        OffsetX = (canvasW - scaledW) / 2.0
        OffsetY = (canvasH - scaledH) / 2.0
        ViewW = scaledW
        ViewH = scaledH
    }

// ============================================================
// Internal wiring
// ============================================================

/// 引擎外层 model：游戏 model + 引擎自持的输入状态
type GameModel<'model> =
    {
        Inner: 'model
        Input: Input
        Time: float
    }

/// 引擎外层消息：引擎自己吃掉 Canvas2DMsg，游戏只见到 'msg
type GameMsg<'msg> =
    | Canvas of Canvas2DMsg
    | App of 'msg

/// 纯计算：将屏幕坐标转换为逻辑坐标（无副作用，易于单元测试）
let private toLogicalPure (t: ViewTransform) (sx: float) (sy: float) =
    screenToLogical t sx sy

/// 带状态的安全转换：实时查询渲染器最新变换，若尚未渲染则返回 None
let private tryToLogical (sx: float) (sy: float) =
    getLastTransform () |> Option.map (fun t -> toLogicalPure t sx sy)
// ============================================================
// Program 构造件 —— 由应用层用 Program.mkProgram 自行装配
// ============================================================

/// 包装游戏 init：注入初始输入状态
let wrapInit (config: GameConfig<'model, 'msg>) () =
    let emptyInput =
        {
            Down = Set.empty
            Pressed = Set.empty
            Released = Set.empty
            PointerX = config.LogicalWidth / 2.0
            PointerY = config.LogicalHeight / 2.0
            PointerDown = false
            PointerPressed = false
            PointerReleased = false
            Touches = []
            TouchesStarted = []
            TouchesEnded = []
            Gamepads = []
        }
    let inner, cmd = config.Init()
    { Inner = inner; Input = emptyInput; Time = 0.0 }, Cmd.map App cmd

/// 包装游戏 update：引擎吃掉 Canvas2DMsg（输入聚合 / 每帧 Step），其余转发给 config.Update
let wrapUpdate (config: GameConfig<'model, 'msg>) (msg: GameMsg<'msg>) (gm: GameModel<'model>) =
    match msg with
    | Canvas(Tick(delta, rawPads)) ->
        let time = gm.Time + delta
        // 手柄是轮询模型：用本帧快照对比上一帧 Down，算出瞬时 Pressed / Released。
        // 上一帧 Down 以 Index 为键。
        let prevDown =
            gm.Input.Gamepads |> List.map (fun g -> g.Index, g.Down) |> Map.ofList
        let threshold = 0.5
        let pads =
            rawPads
            |> Array.map (fun rp ->
                let down = buttonsDown rp.ButtonValues threshold
                let prev = defaultArg (Map.tryFind rp.Index prevDown) Set.empty
                {
                    Index = rp.Index
                    Id = rp.Id
                    Down = down
                    Pressed = Set.difference down prev
                    Released = Set.difference prev down
                    Values = rp.ButtonValues
                    Axes = rp.Axes
                })
            |> Array.toList
        let input = { gm.Input with Gamepads = pads }
        let inner, cmd = config.Step { Delta = delta; Time = time; Input = input } gm.Inner
        // 瞬时输入在 Step 之后统一清空（手柄的 Pressed/Released 也属瞬时，重建 Down-only 快照）
        {
            Inner = inner
            Time = time
            Input =
                { input with
                    Pressed = Set.empty
                    Released = Set.empty
                    PointerPressed = false
                    PointerReleased = false
                    TouchesStarted = []
                    TouchesEnded = []
                    Gamepads = pads |> List.map (fun g -> { g with Pressed = Set.empty; Released = Set.empty }) }
        },
        Cmd.map App cmd

    | Canvas(KeyDown key) ->
        let k = key.ToLowerInvariant()
        // 浏览器自动重复的 keydown 不重复计入 Pressed
        if gm.Input.Down.Contains k then gm, Cmd.none
        else
            { gm with
                Input =
                    { gm.Input with
                        Down = Set.add k gm.Input.Down
                        Pressed = Set.add k gm.Input.Pressed } },
            Cmd.none

    | Canvas(KeyUp key) ->
        let k = key.ToLowerInvariant()
        { gm with
            Input =
                { gm.Input with
                    Down = Set.remove k gm.Input.Down
                    Released = Set.add k gm.Input.Released } },
        Cmd.none

    | Canvas(MouseMove(sx, sy)) ->
        match tryToLogical sx sy with
        | Some(lx, ly) -> { gm with Input = { gm.Input with PointerX = lx; PointerY = ly } }, Cmd.none
        | None -> gm, Cmd.none

    | Canvas(MouseDown(sx, sy)) ->
        let px, py =
            match tryToLogical sx sy with
            | Some(lx, ly) -> lx, ly
            | None -> gm.Input.PointerX, gm.Input.PointerY
        { gm with
            Input =
                { gm.Input with
                    PointerX = px
                    PointerY = py
                    PointerDown = true
                    PointerPressed = true } },
        Cmd.none

    | Canvas(MouseUp(sx, sy)) ->
        match tryToLogical sx sy with
        | Some(lx, ly) ->
            { gm with
                Input =
                    { gm.Input with
                        PointerX = lx
                        PointerY = ly
                        PointerDown = false
                        PointerReleased = true } }, Cmd.none
        | None ->
            // 降级方案：变换尚未就绪时，仅改变按压状态，保留上次坐标
            { gm with Input = { gm.Input with PointerDown = false; PointerReleased = true } }, Cmd.none

    | Canvas(TouchStart(id, x, y)) ->
        let p = { Id = id; X = x; Y = y }
        { gm with
            Input =
                { gm.Input with
                    Touches = p :: gm.Input.Touches
                    TouchesStarted = p :: gm.Input.TouchesStarted } },
        Cmd.none

    | Canvas(TouchMove(id, x, y)) ->
        let touches =
            gm.Input.Touches
            |> List.map (fun t -> if t.Id = id then { t with X = x; Y = y } else t)
        { gm with Input = { gm.Input with Touches = touches } }, Cmd.none

    | Canvas(TouchEnd(id, x, y))
    | Canvas(TouchCancel(id, x, y)) ->
        let ended =
            match gm.Input.Touches |> List.tryFind (fun t -> t.Id = id) with
            Some t -> { t with X = x; Y = y }
            | None -> { Id = id; X = x; Y = y }
        { gm with
            Input =
                { gm.Input with
                    Touches = gm.Input.Touches |> List.filter (fun t -> t.Id <> id)
                    TouchesEnded = ended :: gm.Input.TouchesEnded } },
        Cmd.none
    | App m ->
        let inner, cmd = config.Update m gm.Inner
        { gm with Inner = inner }, Cmd.map App cmd

// 无 React：<canvas> 由静态 HTML 提供，Elmish 的 view 退化为空操作，
// 真正的视图函数是 config.View（由 withCanvas2DDiff 在每次 setState 后调用）。
let emptyView (_: GameModel<'model>) (_: Dispatch<GameMsg<'msg>>) : unit = ()

/// 键盘 / 指针 / rAF 订阅（已包装为 GameMsg）
let subscribe (config: GameConfig<'model, 'msg>) (_: GameModel<'model>) : Sub<GameMsg<'msg>> =
    Sub.map "canvas" Canvas (subscriptions config.CanvasId)

/// diff 渲染配置：letterbox 变换 + 图层 + 按钮命中区
let diffConfig (config: GameConfig<'model, 'msg>) : Canvas2DDiffConfig<GameModel<'model>, GameMsg<'msg>> =
    {
        CanvasId = config.CanvasId
        MaxRenderScale = config.MaxRenderScale
        Render =
            fun ctx cw ch gm ->
                let layers, buttons = config.View ctx gm.Inner
                let s =
                    {
                        transform = letterbox config.LogicalWidth config.LogicalHeight cw ch
                        background = config.Background
                        layers = layers
                    }
                s, buttons |> List.map (fun b -> { X = b.X; Y = b.Y; W = b.W; H = b.H; Msg = Option.map App b.Msg })
    }
