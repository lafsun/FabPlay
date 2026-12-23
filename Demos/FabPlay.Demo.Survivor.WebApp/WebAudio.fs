/// Web 端音频实现：Web Audio API 零资源合成音效（无音频文件）。
module FabPlay.Demo.Survivor.WebApp.WebAudio

open Fable.Core
open FabPlay.Demo.Survivor.Shared
open FabPlay.Demo.Survivor.Game.App

// ==================== 底层 Web Audio 内核 ====================

[<Emit("""
() => {
  if (!globalThis.__svaInit) {
    var AC = window.AudioContext || window.webkitAudioContext;
    globalThis.__svaCtx = AC ? new AC() : null;
    globalThis.__svaMuted = false;
    globalThis.__svaSfxVol = 0.6;
    globalThis.__svaBgmVol = 0.25;
    globalThis.__svaBgmNodes = null;
    globalThis.__svaInit = true;
  }
  return globalThis.__svaCtx;
}
""")>]
let private ensureCtx: unit -> obj = jsNative

[<Emit("""
() => {
  var ctx = globalThis.__svaCtx;
  if (ctx && ctx.state === 'suspended') { ctx.resume(); }
}
""")>]
let private resumeCtx: unit -> unit = jsNative

[<Emit("((m) => { globalThis.__svaMuted = !!m; })($0)")>]
let private setMuted (muted: bool) : unit = jsNative

[<Emit("((v) => { globalThis.__svaSfxVol = v; })($0)")>]
let private setSfxVol (v: float) : unit = jsNative

[<Emit("""
((v) => {
  globalThis.__svaBgmVol = v;
  if (globalThis.__svaBgmNodes) {
    for (var i = 0; i < globalThis.__svaBgmNodes.length; i++) {
      var n = globalThis.__svaBgmNodes[i];
      if (n.gain) n.gain.value = globalThis.__svaMuted ? 0 : v;
    }
  }
})($0)
""")>]
let private setBgmVol (v: float) : unit = jsNative

[<Emit("""
(() => {
  var freq = $0, freqEnd = $1, dur = $2, type = $3, vol = $4;
  var ctx = globalThis.__svaCtx;
  if (!ctx || globalThis.__svaMuted) return;
  try {
    if (ctx.state === 'suspended') { ctx.resume(); }
    var g = ctx.createGain();
    var o = ctx.createOscillator();
    o.type = type || 'sine';
    o.frequency.setValueAtTime(freq, ctx.currentTime);
    if (freqEnd && freqEnd !== freq) {
      o.frequency.exponentialRampToValueAtTime(Math.max(1, freqEnd), ctx.currentTime + dur);
    }
    var v = (globalThis.__svaSfxVol == null ? 0.6 : globalThis.__svaSfxVol) * vol;
    g.gain.setValueAtTime(v, ctx.currentTime);
    g.gain.exponentialRampToValueAtTime(0.001, ctx.currentTime + dur);
    o.connect(g); g.connect(ctx.destination);
    o.start(); o.stop(ctx.currentTime + dur + 0.02);
  } catch (e) {}
})()
""")>]
let private playTone (freq: float) (freqEnd: float) (dur: float) (ttype: string) (vol: float) : unit = jsNative

[<Emit("""
(() => {
  var dur = $0, vol = $1, lp = $2;
  var ctx = globalThis.__svaCtx;
  if (!ctx || globalThis.__svaMuted) return;
  try {
    if (ctx.state === 'suspended') { ctx.resume(); }
    var n = Math.floor(ctx.sampleRate * dur);
    var buf = ctx.createBuffer(1, n, ctx.sampleRate);
    var d = buf.getChannelData(0);
    for (var i = 0; i < n; i++) { d[i] = (Math.random() * 2 - 1) * (1 - i / n); }
    var src = ctx.createBufferSource(); src.buffer = buf;
    var g = ctx.createGain();
    var v = (globalThis.__svaSfxVol == null ? 0.6 : globalThis.__svaSfxVol) * vol;
    g.gain.setValueAtTime(v, ctx.currentTime);
    var f = ctx.createBiquadFilter(); f.type = 'lowpass'; f.frequency.value = lp || 1000;
    src.connect(f); f.connect(g); g.connect(ctx.destination);
    src.start();
  } catch (e) {}
})()
""")>]
let private playNoise (dur: float) (vol: float) (lp: float) : unit = jsNative

[<Emit("""
() => {
  var ctx = globalThis.__svaCtx;
  if (!ctx || globalThis.__svaMuted) return;
  try {
    if (globalThis.__svaBgmNodes) { return; }
    if (ctx.state === 'suspended') { ctx.resume(); }
    var g = ctx.createGain();
    g.gain.value = globalThis.__svaBgmVol == null ? 0.25 : globalThis.__svaBgmVol;
    var o1 = ctx.createOscillator(); o1.type = 'sine'; o1.frequency.value = 110;
    var o2 = ctx.createOscillator(); o2.type = 'triangle'; o2.frequency.value = 165;
    o1.connect(g); o2.connect(g); g.connect(ctx.destination);
    o1.start(); o2.start();
    globalThis.__svaBgmNodes = [o1, o2, g];
  } catch (e) {}
}
""")>]
let private startBgm: unit -> unit = jsNative

[<Emit("""
() => {
  try {
    if (globalThis.__svaBgmNodes) {
      for (var i = 0; i < globalThis.__svaBgmNodes.length; i++) {
        try { globalThis.__svaBgmNodes[i].stop && globalThis.__svaBgmNodes[i].stop(); } catch(e) {}
        try { globalThis.__svaBgmNodes[i].disconnect && globalThis.__svaBgmNodes[i].disconnect(); } catch(e) {}
      }
      globalThis.__svaBgmNodes = null;
    }
  } catch (e) {}
}
""")>]
let private stopBgmNodes: unit -> unit = jsNative

// ==================== IAudio 实现 ====================

let create () : IAudio =
    { new IAudio with
        member _.PlaySfx sfx =
            ensureCtx () |> ignore
            resumeCtx ()
            match sfx with
            | Sfx.Shoot -> playTone 720.0 1200.0 0.08 "square" 0.14
            | Sfx.Hit -> playNoise 0.12 0.25 1200.0; playTone 320.0 180.0 0.10 "square" 0.2
            | Sfx.EnemyDie -> playNoise 0.22 0.35 900.0; playTone 240.0 70.0 0.28 "sawtooth" 0.28
            | Sfx.PlayerHurt -> playTone 420.0 110.0 0.22 "sawtooth" 0.35; playNoise 0.18 0.3 700.0
            | Sfx.LevelUp ->
                playTone 523.0 523.0 0.10 "sine" 0.3
                playTone 659.0 659.0 0.10 "sine" 0.3
                playTone 784.0 1046.0 0.22 "sine" 0.32
            | Sfx.Pickup -> playTone 880.0 1320.0 0.10 "sine" 0.22
            | Sfx.Click -> playTone 600.0 600.0 0.05 "square" 0.2
            | Sfx.Win ->
                playTone 523.0 523.0 0.14 "sine" 0.3
                playTone 784.0 784.0 0.14 "sine" 0.3
                playTone 1046.0 1318.0 0.30 "sine" 0.34
            | Sfx.Lose ->
                playTone 440.0 220.0 0.30 "sawtooth" 0.3
                playTone 220.0 80.0 0.50 "sawtooth" 0.32
                playNoise 0.4 0.3 600.0

        member _.PlayBgm (_bgm, _loop) =
            ensureCtx () |> ignore
            startBgm ()

        member _.StopBgm () = stopBgmNodes ()

        member _.SetSfxVolume v = setSfxVol v
        member _.SetBgmVolume v = setBgmVol v
        member _.SetMuted muted = setMuted muted
    }
