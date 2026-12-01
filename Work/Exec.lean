import Std.Data.HashMap
import Work.Core
import Work.Journal

/-!
# Executors

One interpreter, `eval`, has two settings:

* `parallel`: run each step as soon as its inputs are ready (a `Task` per step), or run steps one
  at a time, depth-first.
* `invoke`: how a single job runs, either in this process or in a worker subprocess.

The three executors in the demo are combinations of those two settings.
-/

open Lean

inductive Phase where
  | pending | running | done | failed | skipped
  deriving BEq, Repr, Inhabited

/-- What we know about one node while a run is in progress. -/
structure NodeState where
  phase     : Phase  := .pending
  location  : String := ""
  startedMs : Nat    := 0
  elapsedMs : Nat    := 0
  detail    : String := ""
  deriving Inhabited

/-- Run one job. Call `onStart` with a short note of where it is running. -/
abbrev Invoker := ∀ {α β : Type}, (onStart : String → IO Unit) → Job α β → α → IO β

/-- Run the job's closure here, in this process. -/
def localInvoker : Invoker := fun onStart j a => do
  onStart "in-process"
  j.run a

/-- Run the job in a fresh copy of this executable: `toywork worker <job>`. The input goes in as
one line of JSON on stdin, and the output comes back as one line of JSON on stdout. Only the job's
*name* crosses the boundary, never its closure. -/
def remoteInvoker : Invoker := fun onStart j a => do
  let exe ← IO.appPath
  let child ← IO.Process.spawn {
    cmd := exe.toString, args := #["worker", j.name]
    stdin := .piped, stdout := .piped, stderr := .inherit }
  onStart s!"pid {child.pid}"
  -- One JSON value per line, each way. We don't wait for EOF: when several workers start at
  -- once, each child can inherit the others' pipe ends, so EOF may arrive late or never.
  child.stdin.putStrLn (j.encodeIn a).compress
  child.stdin.flush
  let out ← child.stdout.getLine
  let code ← child.wait
  if code != 0 then
    throw <| IO.userError s!"worker for {j.name} exited with code {code}"
  let js ← IO.ofExcept (Json.parse out)
  IO.ofExcept (j.decodeOut js)

structure Env where
  parallel : Bool
  invoke   : Invoker
  /-- Called whenever a node's state changes, so a UI can follow along. -/
  report   : String → (NodeState → NodeState) → IO Unit
  /-- One result per label, so a shared step runs only once. Results are stored as JSON
  because steps have different output types, and every output can already be serialised. -/
  memo     : IO.Ref (Std.HashMap String (Task (Except IO.Error Json)))
  /-- Where finished steps are journaled. `none` means nothing is saved, so a crash loses the run. -/
  journal  : Option System.FilePath := none

abbrev Result (α : Type) := Task (Except IO.Error α)

/-- Run one step whose input has arrived (or failed), reporting what happens. -/
def runStep (env : Env) (label : String) (j : Job α β) : Except IO.Error α → IO β
  | .error e => do
    env.report label fun s => { s with phase := .skipped, detail := "an input failed" }
    throw e
  | .ok a => do
    let t0 ← IO.monoMsNow
    try
      let onStart loc := env.report label fun s =>
        { s with phase := .running, location := loc, startedMs := t0 }
      let b ← env.invoke onStart j a
      -- Save the output before reporting success, so "done" in the UI means "durable".
      if let some dir := env.journal then Journal.write dir label (j.encodeOut b)
      let t1 ← IO.monoMsNow
      env.report label fun s =>
        { s with phase := .done, elapsedMs := t1 - t0, detail := (j.encodeOut b).compress }
      return b
    catch e =>
      let t1 ← IO.monoMsNow
      env.report label fun s =>
        { s with phase := .failed, elapsedMs := t1 - t0, detail := toString e }
      throw e

/-- Mark the steps under a journaled step as not needed. They only matter if something else
needs them, and in that case `eval` reaches them later and the mark is overwritten. -/
def markUnneeded (env : Env) : Work α → IO Unit
  | .pure _ => return ()
  | .ap f x => do markUnneeded env f; markUnneeded env x
  | .step l _ input => do
    env.report l fun s =>
      if s.phase == .pending then { s with phase := .skipped, detail := "not needed: a later step is journaled" }
      else s
    markUnneeded env input

/-- Turn a description into running tasks. Walking the tree is quick and happens on this thread;
the jobs run inside the tasks it returns. -/
def eval (env : Env) : Work α → IO (Result α)
  | .pure a => return .pure (.ok a)
  | .ap f x => do
    let tf ← eval env f
    let tx ← eval env x
    return tf.bind fun rf => tx.map fun rx => return (← rf) (← rx)
  | .step label j input => do
    if let some shared := (← env.memo.get)[label]? then
      return shared.map fun r => do
        let js ← r
        (j.decodeOut js).mapError fun e => IO.userError s!"{label}: {e}"
    -- Durable runs check the journal *before* looking at the inputs: a step that already finished
    -- doesn't need its inputs, so the steps upstream of it never run either.
    if let some dir := env.journal then
      if let some js := ← Journal.read? dir label then
        if let .ok b := j.decodeOut js then
          env.report label fun s =>
            { s with phase := .done, location := "journal", elapsedMs := 0, detail := js.compress }
          env.memo.modify (·.insert label (.pure (.ok js)))
          markUnneeded env input
          return .pure (.ok b)
    let tin ← eval env input
    let t ← if env.parallel then
        -- Jobs block (sleep, wait on a subprocess), so each one gets a dedicated thread instead
        -- of tying up the shared task pool.
        IO.mapTask (runStep env label j) tin (prio := .dedicated)
      else do
        let r ← (runStep env label j (← IO.wait tin)).toBaseIO
        pure (.pure r)
    env.memo.modify (·.insert label (t.map (·.map j.encodeOut)))
    return t

inductive Executor where
  | sequential | parallel | remote
  deriving BEq, Repr, Inhabited

def Executor.ofString? : String → Option Executor
  | "sequential" => some .sequential
  | "parallel"   => some .parallel
  | "remote"     => some .remote
  | _            => none

def Executor.name : Executor → String
  | .sequential => "sequential"
  | .parallel   => "parallel"
  | .remote     => "remote"

/-- Run a workflow to completion and return its result. With a `journal` directory the run is
durable: run it again with the same directory after a crash and it picks up where it stopped. -/
def Work.run (w : Work α) (ex : Executor)
    (report : String → (NodeState → NodeState) → IO Unit := fun _ _ => return ())
    (journal : Option System.FilePath := none) : IO α := do
  if let some dir := journal then IO.FS.createDirAll dir
  let env : Env := {
    parallel := ex != .sequential
    invoke   := if ex == .remote then remoteInvoker else localInvoker
    report
    journal
    memo     := ← IO.mkRef {} }
  let t ← eval env w
  IO.ofExcept (← IO.wait t)

/-- The worker side of `remoteInvoker`: read JSON from stdin, run the named job, write JSON. -/
def worker (registry : Registry) (name : String) : IO UInt32 := do
  let some j := registry.find? (·.name == name)
    | IO.eprintln s!"worker: no job named {name}"; return 1
  let input ← (← IO.getStdin).getLine
  let js ← IO.ofExcept (Json.parse input)
  let out ← j.run js
  IO.println out.compress
  return 0
