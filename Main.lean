import Demo.Workflow
import Demo.Web

open Demo

def usage : String :=
  "usage: toywork graph | run (sequential|parallel|remote) [--journal DIR] | dump [tiny] [--mermaid] | serve [port] | worker <job>"

def main (args : List String) : IO UInt32 := do
  match args with
  | ["graph"] =>
    IO.print (describe workflow.nodes)
    return 0
  | "run" :: ex :: rest =>
    let some ex := Executor.ofString? ex | IO.eprintln usage; return 1
    let journal? : Option (Option System.FilePath) := match rest with
      | [] => some none
      | ["--journal", dir] => some (some dir)
      | _ => none
    let some journal := journal? | IO.eprintln usage; return 1
    let t0 ← IO.monoMsNow
    let report label (f : NodeState → NodeState) := do
      let s := f {}
      match s.phase with
      | .running => IO.eprintln s!"  start {label} ({s.location})"
      | .done    => IO.eprintln s!"  done  {label}{if s.location == "journal" then " (from journal)" else ""}"
      | .skipped => IO.eprintln s!"  skip  {label}: {s.detail}"
      | _        => pure ()
    let out ← workflow.run ex report journal
    IO.println out
    IO.println s!"{ex.name}: {(← IO.monoMsNow) - t0} ms"
    return 0
  | ["dump"] => IO.println (← workflow.dump); return 0
  | ["dump", "--mermaid"] => IO.println (← workflow.dumpMermaid); return 0
  | ["dump", "tiny"] => IO.println (← tiny.dump); return 0
  | ["dump", "tiny", "--mermaid"] => IO.println (← tiny.dumpMermaid); return 0
  | ["worker", name] => worker registry name
  | ["serve"] => serve 3000; return 0
  | ["serve", port] => serve (port.toNat?.getD 3000); return 0
  | _ => IO.eprintln usage; return 1
