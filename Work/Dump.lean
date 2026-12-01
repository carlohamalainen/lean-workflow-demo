import Std.Data.HashSet
import Work.Core

/-!
# What a `Work` value looks like in memory

A `Work` value is an ordinary tree of heap objects. Each constructor application (`pure`, `ap`,
`step`) is one small object: a header, then one pointer per field. These functions walk such a
tree and print every object with its real address, so you can see where two fields point to the
*same* object.

`ptrAddrUnsafe` is Lean's version of Python's `id()`. It is `unsafe` because a pure function
returning a memory address could give different answers for equal values, so we only use it
inside `IO`.

Note what is *not* stored: the types. `ap : Work (α → β) → Work α → Work β` takes `α` and `β` as
arguments, but types are erased when compiling. At run time an `ap` object holds just its two
pointers.
-/

namespace Work.Dump

/-- The address of the object `a`, in hex. -/
unsafe def addr (a : α) : String :=
  let hex := String.ofList (Nat.toDigits 16 (ptrAddrUnsafe a).toNat)
  "@" ++ hex

abbrev M := StateM (Std.HashSet USize)

/-- A child line in the tree: a field name and a way to draw that field's value. -/
abbrev Child := String × (String → M (Array String))

def leaf (s : String) : String → M (Array String) := fun _ => return #[s]

/-- Draw `head`, then its children with `├─` and `└─` branches. -/
def tree (head : String) (kids : List Child) (pfx : String) : M (Array String) := do
  let mut out := #[head]
  let mut i := 0
  for (name, draw) in kids do
    i := i + 1
    let last := i == kids.length
    let lines ← draw (pfx ++ if last then "   " else "│  ")
    out := out.push (pfx ++ (if last then "└─ " else "├─ ") ++ name ++ lines[0]!)
    out := out ++ lines.extract 1 lines.size
  return out

/-- `true` the first time we meet this object; after that, `false`. -/
unsafe def firstVisit (a : α) : M Bool := do
  let p := ptrAddrUnsafe a
  if (← get).contains p then return false
  modify (·.insert p)
  return true

unsafe def job (j : Job α β) : String → M (Array String) := fun _ => do
  let head := s!"{addr j} Job \"{j.name}\""
  if ← firstVisit j then
    return #[head ++ "  (fields: name, plus pointers to compiled functions)"]
  else
    return #[head ++ "  ↑ same Job object as above"]

unsafe def work : Work α → String → M (Array String)
  | w, pfx => do
    let head := match w with
      | .pure _ => s!"{addr w} Work.pure"
      | .ap _ _ => s!"{addr w} Work.ap"
      | .step l _ _ => s!"{addr w} Work.step \"{l}\""
    unless ← firstVisit w do
      return #[head ++ "  ↑ already shown: a second pointer to the same object"]
    match w with
    | .pure v => tree head [("value: ", leaf s!"{addr v}  (some value; its type isn't stored)")] pfx
    | .ap f x => tree head [("fn:  ", work f), ("arg: ", work x)] pfx
    | .step l j input =>
      tree head [("label: ", leaf s!"{addr l} \"{l}\""), ("job:   ", job j), ("input: ", work input)] pfx

/-- One Mermaid node per object and one arrow per pointer field, so shared objects show up as boxes
with more than one arrow coming in. -/
unsafe def mermaid (w : Work α) : String :=
  let rec go {α : Type} : Work α → M (Array String)
    | w => do
      let me := "o" ++ ((addr w).drop 1).toString
      unless ← firstVisit w do return #[]
      match w with
      | .pure v =>
        return #[s!"  {me}[\"pure<br/>{addr w}\"]", s!"  {me} -- value --> v{(addr v).drop 1}([\"a value<br/>{addr v}\"])"]
      | .ap f x =>
        let fs ← go f
        let xs ← go x
        return #[s!"  {me}[\"ap<br/>{addr w}\"]",
                 s!"  {me} -- fn --> o{(addr f).drop 1}", s!"  {me} -- arg --> o{(addr x).drop 1}"] ++ fs ++ xs
      | .step l j input =>
        let jid := s!"j{(addr j).drop 1}"
        let jnode := if ← firstVisit j then #[s!"  {jid}[/\"Job {j.name}<br/>{addr j}\"/]"] else #[]
        let is ← go input
        return #[s!"  {me}[\"step {l}<br/>{addr w}\"]",
                 s!"  {me} -- job --> {jid}", s!"  {me} -- input --> o{(addr input).drop 1}"] ++ jnode ++ is
  let lines := ((go w).run' {} : Id _)
  "flowchart TD\n" ++ "\n".intercalate lines.toList

unsafe def textImpl (w : Work α) : IO String :=
  return "\n".intercalate (((work w "").run' {} : Id _)).toList

unsafe def mermaidImpl (w : Work α) : IO String :=
  return mermaid w

end Work.Dump

/-- Print the objects that make up `w`, with their memory addresses. -/
@[implemented_by Work.Dump.textImpl]
opaque Work.dump (w : Work α) : IO String

/-- The same objects as a Mermaid flowchart: one box per object, one arrow per pointer. -/
@[implemented_by Work.Dump.mermaidImpl]
opaque Work.dumpMermaid (w : Work α) : IO String
