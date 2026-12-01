import Lean.Data.Json

/-!
# The journal: one JSON file per finished step

`journal/<label>.json` holds the output of step `<label>`. If the file is there, the step is done
and doesn't run again. That's the whole durability story, and it works because every step's
output is already JSON.

Writes go to a temp file that is then renamed. Renaming within a directory is atomic on POSIX, so a
crash leaves either the old state or the new one, never half a file. (A real system would also
`fsync`; we skip that.)
-/

open Lean System

namespace Journal

/-- Labels like `overlap:intro.md~guide.md` aren't safe as file names. Keep `[A-Za-z0-9._-]` and
percent-encode every other UTF-8 byte, so different labels always get different files. -/
def fileName (label : String) : String :=
  label.toUTF8.foldl (init := "") fun acc b =>
    let c := Char.ofNat b.toNat
    if c.isAlphanum || c == '.' || c == '_' || c == '-' then acc.push c
    else
      let hex := Nat.toDigits 16 b.toNat
      acc ++ "%" ++ String.ofList (if hex.length < 2 then '0' :: hex else hex)

def path (dir : FilePath) (label : String) : FilePath :=
  dir / (fileName label ++ ".json")

/-- The journaled output of `label`, if there is one. A file that can't be parsed counts as
missing, so the step just runs again. -/
def read? (dir : FilePath) (label : String) : IO (Option Json) := do
  let p := path dir label
  unless ← p.pathExists do return none
  return (Json.parse (← IO.FS.readFile p)).toOption

def write (dir : FilePath) (label : String) (js : Json) : IO Unit := do
  let p := path dir label
  let tmp := p.addExtension "tmp"
  IO.FS.writeFile tmp js.compress
  IO.FS.rename tmp p

end Journal
