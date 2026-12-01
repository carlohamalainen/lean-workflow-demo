import Lean.Data.Json

/-!
# Jobs

A `Job α β` is a named `α → IO β` whose input and output can cross a process boundary as JSON.

The name matters: a closure cannot be sent to another machine, but a name can. The worker process
looks the name up in a `Registry` and runs its own copy of the same code.
-/

open Lean

structure Job (α β : Type) where
  name      : String
  run       : α → IO β
  encodeIn  : α → Json
  decodeIn  : Json → Except String α
  encodeOut : β → Json
  decodeOut : Json → Except String β

/-- Build a job from any function whose input and output types have JSON instances. -/
def job [ToJson α] [FromJson α] [ToJson β] [FromJson β] (name : String) (run : α → IO β) : Job α β :=
  { name, run, encodeIn := toJson, decodeIn := fromJson?, encodeOut := toJson, decodeOut := fromJson? }

/-- A job with its types erased to `Json → IO Json`, so jobs of different types fit in one list. -/
structure ErasedJob where
  name : String
  run  : Json → IO Json

def Job.erase (j : Job α β) : ErasedJob where
  name := j.name
  run js := do
    let a ← IO.ofExcept (j.decodeIn js)
    return j.encodeOut (← j.run a)

/-- Everything a worker process knows how to run. -/
abbrev Registry := List ErasedJob
