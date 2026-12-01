import Work.Job

/-!
# The `Work` applicative

`Work α` describes a computation that will produce an `α`.

Constructors:

* `pure a`: a value we already have.
* `ap f x`: apply a function to an argument, where both come from other work. This is pure glue code.
* `step label job input`: a node in the graph. Run `job` on the result of `input`. The `label` is
  the node's identity, and two `step`s with the same label are the same node.

There is deliberately no `bind`. With `bind : Work α → (α → Work β) → Work β` the rest of the
workflow would be hidden inside a function, and we could not draw the graph without running it.
-/

inductive Work : Type → Type 1 where
  | pure : α → Work α
  | ap   : Work (α → β) → Work α → Work β
  | step : (label : String) → Job α β → Work α → Work β

instance : Applicative Work where
  pure := .pure
  seq f x := .ap f (x ())

/-- Add a node to the graph: run `j` on the output of `input`. -/
def Work.call (label : String) (j : Job α β) (input : Work α) : Work β :=
  .step label j input
