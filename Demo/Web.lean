import Datastar
import Std.Async
import Std.Http
import Std.Net.Addr
import Work
import Demo.Workflow

/-!
# A live dashboard with Datastar
-/

open Std Async Http Server
open Datastar

namespace Demo

structure RunInfo where
  executor   : Option Executor := none
  running    : Bool   := false
  startedMs  : Nat    := 0
  finishedMs : Nat    := 0
  outcome    : String := ""
  failed     : Bool   := false
  durable    : Bool   := false

/-- Signals the browser sends with each `@post`: the "durable" checkbox. -/
structure RunSignals where
  durable : Bool := false
  deriving Lean.FromJson

-- A structure holding a `Work String` would live in `Type 1`, and `IO` only returns values in
-- `Type`. So the dashboard keeps the extracted graph, and refers to `workflow` directly.
structure Dash where
  nodes    : Array Node
  stages   : Std.HashMap String Nat
  states   : IO.Ref (Std.HashMap String NodeState)
  info     : IO.Ref RunInfo
  /-- Bumped on every change, so `/updates` knows when to re-render. -/
  version  : IO.Ref Nat
  /-- Durable runs journal their steps here, relative to the working directory. -/
  journal  : System.FilePath := "journal"

/-- Show what is already in the journal. After a crash and restart, the page shows the finished
steps right away. -/
def journaledStates (dir : System.FilePath) (nodes : Array Node) :
    IO (Std.HashMap String NodeState) := do
  let mut m := {}
  for n in nodes do
    if let some js ← Journal.read? dir n.label then
      m := m.insert n.label { phase := .done, location := "journal", detail := js.compress }
  return m

def Dash.new (w : Work String) : IO Dash := do
  let nodes := w.nodes
  let journal : System.FilePath := "journal"
  return { nodes, stages := _root_.stages nodes, journal
           states := ← IO.mkRef (← journaledStates journal nodes)
           info := ← IO.mkRef {}, version := ← IO.mkRef 0 }

/-! ## Rendering -/

def escape (s : String) : String :=
  s.foldl (init := "") fun acc c =>
    match c with
    | '<' => acc ++ "&lt;" | '>' => acc ++ "&gt;" | '&' => acc ++ "&amp;"
    | '"' => acc ++ "&quot;" | c => acc.push c

def secs (ms : Nat) : String :=
  let tenths := (ms + 50) / 100
  s!"{tenths / 10}.{tenths % 10}s"

def _root_.Phase.css : Phase → String
  | .pending => "pending" | .running => "running" | .done => "done"
  | .failed => "failed" | .skipped => "skipped"

def truncate (s : String) (n : Nat := 90) : String :=
  if s.length ≤ n then s else (s.take n).toString ++ "…"

def card (now : Nat) (i : Nat) (n : Node) (s : NodeState) : String :=
  let deps := if n.deps.isEmpty then "no inputs" else "← " ++ ", ".intercalate n.deps.toList
  let line := match s.phase with
    | .pending => "waiting"
    | .running => s!"running · {s.location} · {secs (now - s.startedMs)}"
    | .done    => s!"done · {s.location} · {secs s.elapsedMs}"
    | .failed  => s!"failed · {s.location} · {secs s.elapsedMs}"
    | .skipped => "skipped"
  let out := if s.detail.isEmpty then "" else
    s!"<div class=\"out\">{escape (truncate s.detail)}</div>"
  s!"<div id=\"node-{i}\" class=\"card {s.phase.css}\">\
      <div class=\"label\">{escape n.label}</div>\
      <div class=\"job\">{escape n.job} <span class=\"deps\">{escape deps}</span></div>\
      <div class=\"meta\">{escape line}</div>{out}</div>"

def button (running : Bool) (ex : Executor) : String :=
  let disabled := if running then " disabled" else ""
  s!"<button data-on:click=\"@post('/run/{ex.name}')\"{disabled}>Run {ex.name}</button>"

def render (d : Dash) : IO String := do
  let now ← IO.monoMsNow
  let states ← d.states.get
  let info ← d.info.get
  let maxStage := d.stages.fold (fun m _ v => max m v) 0
  let mut cols := ""
  for stage in [0:maxStage + 1] do
    let mut cards := ""
    for h : i in [0:d.nodes.size] do
      let n := d.nodes[i]
      if d.stages.getD n.label 0 == stage then
        cards := cards ++ card now i n (states.getD n.label {})
    cols := cols ++ s!"<div class=\"col\"><h3>stage {stage}</h3>{cards}</div>"
  let busy := states.fold (fun acc _ s => acc + s.elapsedMs) 0
  let fromJournal := states.fold (fun acc _ s => if s.location == "journal" then acc + 1 else acc) 0
  let status := match info.executor with
    | none =>
      if fromJournal == 0 then "Nothing has run yet. The graph below comes from the workflow value alone."
      else s!"The journal already holds {fromJournal} of {d.nodes.size} steps. Tick durable and run to resume."
    | some ex =>
      let mode := if info.durable then s!"{ex.name}, durable" else ex.name
      if info.running then s!"{mode}: running · {secs (now - info.startedMs)}"
      else
        let reused := if fromJournal == 0 then "" else s!" · {fromJournal} steps from the journal"
        s!"{mode}: {if info.failed then "failed" else "finished"} in \
           {secs (info.finishedMs - info.startedMs)} wall clock · {secs busy} of job time{reused}"
  let outcome := if info.outcome.isEmpty then "" else
    s!"<pre class=\"{if info.failed then "outcome failed" else "outcome"}\">{escape info.outcome}</pre>"
  let disabled := if info.running then " disabled" else ""
  let buttons := String.join ([.sequential, .parallel, .remote].map (button info.running)) ++
    s!"<span class=\"sep\"></span>\
       <button data-on:click=\"@post('/journal/clear')\"{disabled}>Clear journal</button>\
       <button class=\"danger\" data-on:click=\"@post('/crash')\">Crash server</button>"
  return s!"<div id=\"app\"><div class=\"bar\">{buttons}<span class=\"status\">{escape status}</span></div>\
            <div class=\"grid\">{cols}</div>{outcome}</div>"

/-! ## Running -/

def Dash.bump (d : Dash) : IO Unit := d.version.modify (· + 1)

def Dash.report (d : Dash) (label : String) (f : NodeState → NodeState) : IO Unit := do
  d.states.modify fun m => m.insert label (f (m.getD label {}))
  d.bump

/-- Start a run in the background, unless one is already going. A durable run journals to
`d.journal`, so running it again after a crash resumes it. -/
def Dash.start (d : Dash) (ex : Executor) (durable : Bool) : IO Unit := do
  let t0 ← IO.monoMsNow
  let claimed ← d.info.modifyGet fun i =>
    if i.running then (false, i)
    else (true, { executor := some ex, running := true, startedMs := t0, durable })
  unless claimed do return
  d.states.set {}
  d.bump
  let journal := if durable then some d.journal else none
  let _ ← IO.asTask (prio := .dedicated) do
    let r ← (workflow.run ex d.report journal).toBaseIO
    let t1 ← IO.monoMsNow
    d.info.modify fun i => match r with
      | .ok out => { i with running := false, finishedMs := t1, outcome := out }
      | .error e => { i with running := false, finishedMs := t1, outcome := toString e, failed := true }
    d.bump

/-- Delete the journal, so the next durable run starts from scratch. -/
def Dash.clearJournal (d : Dash) : IO Unit := do
  if (← d.info.get).running then return
  if ← d.journal.pathExists then IO.FS.removeDirAll d.journal
  d.states.set {}
  d.info.set {}
  d.bump

/-! ## HTTP -/

def indexHtml : String := include_str "index.html"

def updates (d : Dash) : ContextAsync (Response Body.Any) :=
  sseResponse fun sse => do
    let mut seen : Option Nat := none
    repeat
      let v ← d.version.get
      -- While a run is going, re-render every tick anyway so the timers move.
      if seen != some v || (← d.info.get).running then
        sse.send <| patchElements (← render d)
        seen := some v
      sleep (.ofNat 100)

def app (d : Dash) (req : Request Body.Stream) : ContextAsync (Response Body.Any) := do
  match req.line.method, (toString req.line.uri.path).splitOn "/" with
  | .get, ["", ""] => Response.ok |>.html indexHtml
  | .get, ["", "updates"] => updates d
  | .post, ["", "run", name] =>
    match Executor.ofString? name with
    | some ex =>
      let durable := match ← readSignals (α := RunSignals) req with
        | .ok s => s.durable
        | .error _ => false
      d.start ex durable
      sseResponse fun _ => return ()
    | none => Response.notFound |>.text "Unknown executor"
  | .post, ["", "journal", "clear"] =>
    d.clearJournal
    sseResponse fun _ => return ()
  | .post, ["", "crash"] =>
    -- Like `kill -9`: no cleanup and no goodbye. Whatever is in the journal is all that's left.
    IO.eprintln "crash requested: exiting immediately"
    IO.Process.exit 137
  | _, _ => Response.notFound |>.text "Not found"

def serve (port : Nat) : IO Unit := do
  let d ← Dash.new workflow
  Async.block do
    let addr : Std.Net.SocketAddressV4 := ⟨.ofParts 127 0 0 1, port.toUInt16⟩
    let server ← Server.serve addr <| Handler.ofFn (app d)
    IO.println s!"Listening on http://127.0.0.1:{port}"
    (← IO.getStdout).flush
    server.waitShutdown

end Demo
