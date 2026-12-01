import Std.Data.HashMap
import Work.Core

structure Node where
  label : String
  job   : String
  deps  : Array String
  deriving Repr, Inhabited

namespace Work

/-- Labels of the steps that `w` reads from directly, looking through `pure` and `ap` glue. -/
def frontier : Work α → Array String
  | .pure _       => #[]
  | .ap f x       => f.frontier ++ x.frontier
  | .step l _ _   => #[l]

/-- Visit inputs before the node that uses them, so the result comes out in topological order.
A label that was already seen is shared, and we don't revisit it. -/
def collect : Work α → StateM (Array Node) Unit
  | .pure _ => return ()
  | .ap f x => do f.collect; x.collect
  | .step l j input => do
    if (← get).any (·.label == l) then return
    input.collect
    let deps := input.frontier.foldl (fun acc d => if acc.contains d then acc else acc.push d) #[]
    modify (·.push { label := l, job := j.name, deps })

/-- The nodes of the workflow in topological order. -/
def nodes (w : Work α) : Array Node :=
  (w.collect.run #[]).2

end Work

/-- The stage of each node: 0 for nodes with no inputs, otherwise one more than the deepest input.
Nodes in the same stage don't depend on each other, so they can run at the same time. -/
def stages (nodes : Array Node) : Std.HashMap String Nat :=
  nodes.foldl (init := {}) fun m n =>
    let d := n.deps.foldl (fun acc dep => max acc (m.getD dep 0 + 1)) 0
    m.insert n.label d

/-- A text view of the graph, for the terminal. -/
def describe (nodes : Array Node) : String := Id.run do
  let st := stages nodes
  let mut out := ""
  for n in nodes do
    let deps := if n.deps.isEmpty then "" else " ← " ++ ", ".intercalate n.deps.toList
    out := out ++ s!"[stage {st.getD n.label 0}] {n.label} ({n.job}){deps}\n"
  return out
