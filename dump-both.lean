
import Demo.Workflow

/-- Print the text dump and the Mermaid dump of `tiny` from one process, so the addresses match. -/
def main : IO Unit := do
  IO.println (← Demo.tiny.dump)
  IO.println ""
  IO.println "```mermaid"
  IO.println (← Demo.tiny.dumpMermaid)
  IO.println "```"
