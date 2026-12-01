import Std.Data.HashMap
import Work

/-!
# An example workflow: ingesting three documents

Fetch three documents, split each into words, count each one's words, compare two of them, and
write a summary. Every job sleeps, standing in for slow IO, so you can watch the graph run.

```
fetch:intro.md ── words:intro.md ──┬── stats:intro.md ──┐
                                   └──┐                 │
fetch:guide.md ── words:guide.md ─────┴─ overlap:… ─────┼── summary
                                   └──── stats:guide.md ┤
fetch:faq.md ──── words:faq.md ──────── stats:faq.md ───┘
```
-/

open Lean

namespace Demo

structure DocReq where
  name    : String
  delayMs : Nat
  deriving ToJson, FromJson

structure Doc where
  name : String
  text : String
  deriving ToJson, FromJson

structure Words where
  name  : String
  words : Array String
  deriving ToJson, FromJson

structure Stats where
  name  : String
  count : Nat
  top   : Array (String × Nat)
  deriving ToJson, FromJson

structure Overlap where
  a       : String
  b       : String
  shared  : Nat
  /-- Shared words as a percentage of all distinct words in either document (Jaccard index). -/
  percent : Nat
  deriving ToJson, FromJson

structure Summary where
  stats   : Array Stats
  overlap : Overlap
  deriving ToJson, FromJson

/-! ## Plain functions -/

/-- Built-in documents, standing in for files on disk or pages on the web. -/
def corpus : List (String × String) := [
  ("intro.md", "A workflow is a graph of steps. Each step reads the output of earlier steps. \
    Because the workflow is a value, we can draw the graph before any step runs."),
  ("guide.md", "To build a workflow, wrap each slow function as a step and connect the steps. \
    The executor runs each step when its inputs are ready, and steps that do not depend on \
    each other run at the same time."),
  ("faq.md", "Why name every step? A name lets a worker find the code, and lets the journal \
    remember which steps already finished.")]

def stopWords : List String :=
  ["a", "an", "and", "the", "of", "is", "to", "we", "can", "each", "it", "do", "not", "at",
   "any", "are", "its", "when", "that", "which", "why", "lets", "as", "before", "because", "same"]

/-- Lowercase, split on anything that isn't a letter, and drop very common words. -/
def tokenizeText (text : String) : Array String :=
  let words := (text.toLower.split (fun c => !c.isAlpha)).map (·.toString)
  (words.filter fun w => !w.isEmpty && !stopWords.contains w).toArray

/-- The `n` most frequent words, ties broken alphabetically. -/
def topWords (n : Nat) (words : Array String) : Array (String × Nat) :=
  let counts := words.foldl (init := (∅ : Std.HashMap String Nat)) fun m w => m.insert w (m.getD w 0 + 1)
  let sorted := counts.toArray.qsort fun (w₁, c₁) (w₂, c₂) => c₁ > c₂ || (c₁ == c₂ && w₁ < w₂)
  sorted.extract 0 n

def distinct (words : Array String) : Array String :=
  words.foldl (init := #[]) fun acc w => if acc.contains w then acc else acc.push w

/-! ## Jobs: named, serialisable, and slow on purpose -/

def fetchDoc : Job DocReq Doc := job "fetchDoc" fun r => do
  IO.sleep r.delayMs.toUInt32
  let some text := corpus.lookup r.name
    | throw <| IO.userError s!"no document named {r.name}"
  return { name := r.name, text }

def tokenize : Job Doc Words := job "tokenize" fun d => do
  IO.sleep 700
  return { name := d.name, words := tokenizeText d.text }

def wordStats : Job Words Stats := job "wordStats" fun w => do
  IO.sleep 900
  return { name := w.name, count := w.words.size, top := topWords 3 w.words }

def overlap : Job (Words × Words) Overlap := job "overlap" fun (a, b) => do
  IO.sleep 1200
  let da := distinct a.words
  let db := distinct b.words
  let shared := (da.filter db.contains).size
  let union := da.size + db.size - shared
  return { a := a.name, b := b.name, shared, percent := if union == 0 then 0 else shared * 100 / union }

def summarize : Job Summary String := job "summarize" fun s => do
  IO.sleep 500
  let docs := s.stats.toList.map fun st =>
    s!"{st.name}: {st.count} words, top {", ".intercalate (st.top.toList.map (·.1))}"
  let o := s.overlap
  return s!"{"; ".intercalate docs}. {o.a} and {o.b} share {o.shared} words ({o.percent}%)."

/-- Every job a worker process can run. Leave one out and the remote executor fails on it. -/
def registry : Registry :=
  [fetchDoc.erase, tokenize.erase, wordStats.erase, overlap.erase, summarize.erase]

/-! ## The workflow -/

def fetch (name : String) (delayMs : Nat) : Work Doc :=
  Work.call s!"fetch:{name}" fetchDoc (pure { name, delayMs })

def wordsOf (name : String) (delayMs : Nat) : Work Words :=
  Work.call s!"words:{name}" tokenize (fetch name delayMs)

def workflow : Work String :=
  let intro := wordsOf "intro.md" 1500
  let guide := wordsOf "guide.md" 2500
  let faq   := wordsOf "faq.md" 1000
  let stats name w := Work.call s!"stats:{name}" wordStats w
  -- `intro` and `guide` each feed two steps. Their labels match, so each runs only once.
  let both := Work.call "overlap:intro.md~guide.md" overlap (Prod.mk <$> intro <*> guide)
  let summary := (fun i g f o => Summary.mk #[i, g, f] o)
    <$> stats "intro.md" intro <*> stats "guide.md" guide <*> stats "faq.md" faq <*> both
  Work.call "summary" summarize summary

/-- A three-step workflow for looking at memory: `intro` is used twice, but it is one object. -/
def tiny : Work Overlap :=
  let intro := wordsOf "intro.md" 1500
  Work.call "overlap:intro.md~intro.md" overlap (Prod.mk <$> intro <*> intro)

end Demo
