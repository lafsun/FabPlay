/// 场景栈 / 状态机。
///
/// 一个「场景」封装某一游戏阶段（菜单、战斗、暂停、结算…）的 init/step/update/view 与生命周期回调。
/// SceneStack 是不可变栈：导航操作（push/pop/replace/reset）作用于当前 model 并返回新 model，
/// 完全契合 Elmish 的不可变更新模型。
///
/// 设计要点：
/// - 栈顶场景接收输入与帧推进；被遮住的下层场景被「挂起」，不再 step/update，但可选择是否继续绘制
///   （见 Scene.DrawBelow，用于暂停菜单下层半透明覆盖时露出战斗画面）。
/// - push 时旧栈顶收到 Suspend，新场景收到 Enter；pop 时旧栈顶收到 Exit，新栈顶收到 Resume。
/// - init 返回 Cmd 用于进入场景时的异步加载；enter/exit/suspend/resume 仅做同步状态调整，不派发 Cmd。
module FabPlay.Elmish.Scene

open Elmish
open Browser.Types
open Fable.Elmish.Canvas2D
open FabPlay.Elmish.Game

/// 一个场景。'model/'msg 是整个游戏共享的 model 与消息类型，
/// 场景通过 update/step 读写同一份大 model（或用可区分联合把各场景状态装进 model 的某字段）。
type Scene<'model, 'msg> = {
    /// 场景名（调试 / 日志用）
    Name: string
    /// 进入场景时的初始化：返回初始 model 与 Cmd（如加载资源）
    Init: unit -> 'model * Cmd<'msg>
    /// 每帧推进（仅栈顶场景收到）
    Step: Frame -> 'model -> 'model * Cmd<'msg>
    /// 处理离散消息（仅栈顶场景收到）
    Update: 'msg -> 'model -> 'model * Cmd<'msg>
    /// 渲染：返回该场景的图层列表
    View: CanvasRenderingContext2D -> 'model -> Layer list
    /// 变为栈顶时调用（首次进入或被 pop 露出）
    Enter: 'model -> 'model
    /// 被新场景遮住时调用（有场景 push 到其上）
    Suspend: 'model -> 'model
    /// 因上方场景 pop 而重新成为栈顶时调用
    Resume: 'model -> 'model
    /// 从栈中移除时调用（pop 或被 replace）
    Exit: 'model -> 'model
    /// 当本场景不在栈顶时是否仍绘制其 View（true = 半透明覆盖层下露出下层）
    DrawBelow: bool
}

[<RequireQualifiedAccess>]
module Scene =

    /// 用最小必填字段构造场景，生命周期回调默认为恒等函数、DrawBelow=false。
    let create
        (name: string)
        (init: unit -> 'model * Cmd<'msg>)
        (step: Frame -> 'model -> 'model * Cmd<'msg>)
        (update: 'msg -> 'model -> 'model * Cmd<'msg>)
        (view: CanvasRenderingContext2D -> 'model -> Layer list)
        : Scene<'model, 'msg> =
        {
            Name = name
            Init = init
            Step = step
            Update = update
            View = view
            Enter = id
            Suspend = id
            Resume = id
            Exit = id
            DrawBelow = false
        }

/// 场景栈：List.head 为栈顶，列表顺序为 顶 -> 底。
type SceneStack<'model, 'msg> = {
    Scenes: Scene<'model, 'msg> list
}

[<RequireQualifiedAccess>]
module SceneStack =

    /// 空栈
    let empty<'model, 'msg> : SceneStack<'model, 'msg> = { Scenes = [] }

    /// 栈顶场景（无则 None）
    let tryTop (stack: SceneStack<'model, 'msg>) =
        match stack.Scenes with top :: _ -> Some top | [] -> None

    /// 当前栈深度
    let depth (stack: SceneStack<'model, 'msg>) = stack.Scenes.Length

    /// 用一个场景初始化栈（触发其 Enter）
    let init (scene: Scene<'model, 'msg>) (model: 'model) : SceneStack<'model, 'msg> * 'model * Cmd<'msg> =
        let m, cmd = scene.Init ()
        let m = scene.Enter m
        { Scenes = [ scene ] }, m, cmd

    /// push 新场景：挂起当前栈顶，初始化并 Enter 新场景。
    let push (scene: Scene<'model, 'msg>) (stack: SceneStack<'model, 'msg>) (model: 'model) =
        let m, cmd = scene.Init ()
        let m =
            match stack.Scenes with
            | top :: _ -> top.Suspend m
            | [] -> m
        let m = scene.Enter m
        { stack with Scenes = scene :: stack.Scenes }, m, cmd

    /// pop 栈顶：Exit 它并 Resume 露出的新栈顶；栈空时无操作。
    let pop (stack: SceneStack<'model, 'msg>) (model: 'model) =
        match stack.Scenes with
        | top :: below :: rest ->
            let m = top.Exit model
            let m = below.Resume m
            { stack with Scenes = below :: rest }, m, Cmd.none
        | [ top ] ->
            // 仅剩一个场景也允许 pop：Exit 后栈空
            let m = top.Exit model
            { Scenes = [] }, m, Cmd.none
        | [] -> stack, model, Cmd.none

    /// 替换栈顶：Exit 旧栈顶，初始化并 Enter 新场景；不触发下层 Resume/Suspend。
    let replace (scene: Scene<'model, 'msg>) (stack: SceneStack<'model, 'msg>) (model: 'model) =
        let m0, cmd = scene.Init ()
        let stack1, m1 =
            match stack.Scenes with
            | top :: rest ->
                { stack with Scenes = scene :: rest }, top.Exit m0
            | [] -> { stack with Scenes = [ scene ] }, m0
        let m2 = scene.Enter m1
        stack1, m2, cmd

    /// 清空栈并以单一场景重建（先 Exit 所有旧场景，从底到顶依次调用）。
    let reset (scene: Scene<'model, 'msg>) (stack: SceneStack<'model, 'msg>) (model: 'model) =
        let m = (model, stack.Scenes) ||> List.fold (fun m s -> s.Exit m)
        let m, cmd = scene.Init ()
        let m = scene.Enter m
        { Scenes = [ scene ] }, m, cmd

    /// 推进一帧：仅栈顶场景的 Step 被调用。
    let step (frame: Frame) (stack: SceneStack<'model, 'msg>) (model: 'model) =
        match stack.Scenes with
        | top :: _ -> top.Step frame model
        | [] -> model, Cmd.none

    /// 处理消息：仅栈顶场景的 Update 被调用。
    let update (msg: 'msg) (stack: SceneStack<'model, 'msg>) (model: 'model) =
        match stack.Scenes with
        | top :: _ -> top.Update msg model
        | [] -> model, Cmd.none

    /// 渲染：从栈底向栈顶收集需要绘制的场景 View。
    /// 栈顶一定绘制；非栈顶场景仅当它之上的每一层都设置了 DrawBelow=true（半透明覆盖）时才绘制。
    /// 一旦遇到 DrawBelow=false 的场景，它之下的所有场景都被遮挡，不再绘制。
    let view (ctx: CanvasRenderingContext2D) (stack: SceneStack<'model, 'msg>) (model: 'model) : Layer list =
        // stack.Scenes 为 顶..底 顺序（List.head 是栈顶）。
        // 从栈顶向下取场景，遇到首个 DrawBelow=false 的非栈顶场景时停止（包含它自身）。
        let rec collect (scenes: Scene<'model, 'msg> list) (isTop: bool) : Scene<'model, 'msg> list =
            match scenes with
            | [] -> []
            | s :: rest ->
                if isTop || s.DrawBelow then
                    s :: collect rest false
                else
                    // s 不透明，其下的场景全部被遮挡；但 s 自身仍需绘制
                    [ s ]
        // collect 得到 顶..底，反转成 底..顶 以保证正确的图层叠加顺序
        collect stack.Scenes true
        |> List.rev
        |> List.collect (fun s -> s.View ctx model)
