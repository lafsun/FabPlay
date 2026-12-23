module FabPlay.Demo.Survivor.WebApp.App

open Fable.Core
open FabPlay.Demo.Survivor.WebApp

// 帧诊断埋点默认关闭（enabled = false），此处只挂载控制台入口 __fabdiag。
Fable.Elmish.Canvas2DDiagnostics.install ()

// 浏览器平台是核心包的默认实现，无需显式 install。
FabPlay.Demo.Survivor.Game.App.run
    (PlatformStorage.createLocalStorage ())
    (WebAudio.create ())
    "game-canvas"
