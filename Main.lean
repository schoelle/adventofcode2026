import Adventofcode2026.Day1

def main (args: List String) : IO Unit :=
  match args with
  | day :: part :: inputfile :: _ => do
    let input ← IO.FS.readFile inputfile
    let parts : List (String -> String) :=
      match day with
      | "1" => day1_parts
      | _ => []
    let result := parts[(part.toNat! - 1)]! input
    IO.println result
  | _ => IO.println "Usage: ./adventofcode2026 <day> <part> <inputfile>"
