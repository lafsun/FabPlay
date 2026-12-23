# FabPlay

A pure-F# 2D game framework compiled to JavaScript with [Fable](https://fable.io/) and structured around [Elmish](https://elmish.github.io/elmish/). One codebase targets the browser, WeChat Mini Games, and Douyin (TikTok) Mini Games through a thin platform abstraction; a separate dependency-free core provides reusable game algorithms and AI building blocks.

## Highlights

- **Declarative Canvas 2D DSL** — describe a frame as a list of `Draw` values and `Layer`s, with offscreen caching and diff-based redraws instead of ad-hoc imperative painting.
- **Platform seam** — the engine contains no `window`/`document`/`wx`/`tt` references outside the platform adapters. Hosts implement `IPlatformSurface` and `IPlatformServices` (audio, storage, vibration) and install them before startup; the browser implementation is built in and used by default.
- **Stable frame pacing** — time-borrowing / debt repayment smooths variable frame intervals, plus dirty-rectangle clearing, integer-aligned backing store sizing, and opaque-layer detection to avoid full-screen fills and GPU rasterization spikes.
- **Fixed logical resolution** — letterbox transform maps logical coordinates to physical pixels, so gameplay code is resolution-independent.
- **Step / Update separation** — per-frame input snapshots (keyboard, pointer, multi-touch, W3C standard gamepad with transient `Pressed`/`Released` auto-reset) are decoupled from message handling.
- **Pure-F# core** — immutable, deterministic, seedable modules with no external package dependencies, suitable for replays and deterministic simulation.
- **Built-in runtime diagnostics** — opt-in frame profiler (`__fabdiag`), disabled by default with negligible overhead.

## Projects

| Project | Description |
| --- | --- |
| `Fable.Elmish.Canvas2D` | Core rendering engine: platform abstraction, frame loop and input subscriptions, `Draw` DSL, `Layer` caching, gradients/paths/text/sprites, asset loader, and diagnostics. |
| `Fable.Elmish.Canvas2D.WeChat` | WeChat Mini Game adapter mapping `IPlatformSurface` / services onto `wx.*` (`createCanvas`, `getSystemInfoSync`, touch events, `requestAnimationFrame`). |
| `Fable.Elmish.Canvas2D.Douyin` | Douyin Mini Game adapter mapping the same interfaces onto `tt.*`. |
| `FabPlay.Core` | Dependency-free F# library: math, seeded RNG, noise, geometry, timeline, tween, scheduler, coroutine, FSM, pathfinding, steering, behavior tree, utility AI, GOAP, interpolation buffer, replay recording, fixed clock. |
| `FabPlay.Elmish.Game` | Game-level framework: `GameConfig`/`GameModel`/`GameMsg` wiring, camera and camera effects, scenes, object pool, particles, collision, projectiles, stats/modifiers, cooldowns, waves, spawner, culling, HUD, inventory, loot tables, achievements, save slots, audio bus, sprite animation, motion. |
| `Demos/FabPlay.Demo.Survivor.Shared` | Platform-agnostic "Survivor" game rules and world state (960x600 logical arena, 120s survival goal). |
| `Demos/FabPlay.Demo.Survivor.Game` | Elmish `Program` assembly combining the shared world with rendering, camera FX, particles, and HUD. |
| `Demos/FabPlay.Demo.Survivor.WebApp` | Browser entry point with `localStorage` persistence and zero-asset Web Audio synthesized sound, bundled with Vite. |

## Requirements

- .NET 8 SDK (the solution targets `net8.0`; local Fable 5.0.0 tool is declared in `.config/dotnet-tools.json`)
- Node.js and npm or pnpm (for the Vite-based web demo)
- WeChat DevTools / Douyin DevTools (only for the respective mini-game targets)

## Quick Start (Web Demo)

```bash
dotnet tool restore
dotnet build FabPlay.sln

cd Demos/FabPlay.Demo.Survivor.WebApp
npm install
npm run dev
```

`npm run dev` runs `dotnet fable watch --run vite` and opens the demo at `http://localhost:3100`.

To produce a production build:

```bash
npm run build
```

This runs `dotnet fable -c Release` followed by `vite build`, writing to `dist/`.

## Using the Engine on Other Platforms

Call the platform's `install` function before starting the Elmish program so the engine uses `wx.*` or `tt.*` instead of the browser defaults, and provide `IStorage` / `IAudio` implementations from the corresponding services module. The shared game layer (`Demos/FabPlay.Demo.Survivor.Game`) only requires those interfaces, so the same simulation and rendering code runs across hosts.

## Frame Diagnostics

Runtime probes are compiled in but disabled by default (`enabled = false`). If the host entry point calls `Fable.Elmish.Canvas2DDiagnostics.install ()`, the following helpers are available in the browser DevTools or mini-game console:

```js
__fabdiag.enable()   // start collecting
__fabdiag.report()   // print statistics
__fabdiag.reset()    // clear buffers
__fabdiag.disable()  // stop collecting
```

Key metrics: `interval` (raw frame interval) vs `deltaMs` (time handed to physics), `debtMs` (unpaid time debt), `d(fruitStep)` (first-order displacement jitter), and `physics / real time` (< 1 means frame-time clamping slowed the simulation). See `tools/frame-diagnostics/README.md` for the full investigation notes and tuning lessons (currently in Chinese).

## NuGet Packages

`Fable.Elmish.Canvas2D`, `Fable.Elmish.Canvas2D.WeChat`, `Fable.Elmish.Canvas2D.Douyin`, and `FabPlay.Elmish.Game` are packable projects (`IsPackable=true`). Because Fable compiles F# sources rather than DLLs, each package ships its `.fs` and `.fsproj` files under `fable/`.

## Status

Under active development (branches `dev1`–`dev3`); APIs may change between versions. No license file has been added yet.
