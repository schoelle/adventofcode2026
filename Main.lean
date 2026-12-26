import Adventofcode2026.Day1
import Adventofcode2026.Day2
import Adventofcode2026.Day3
import Adventofcode2026.Day4
import Adventofcode2026.Day5
import Adventofcode2026.Day6
import Adventofcode2026.Day7
import Adventofcode2026.Day8
import Adventofcode2026.Day9
import Adventofcode2026.Day10
import Adventofcode2026.Day11
import Adventofcode2026.Day12

def usage (_ : input) : String :=
  "Usage: ./adventofcode2026 <day> <part> <inputfile> (day = 1-12, part=1 or 2)"

def main (args: List String) : IO Unit :=
  match args with
  | day :: part :: inputfile :: _ => do
    let input ← IO.FS.readFile inputfile
    let parts : List (String -> String) :=
      match day with
      | "1" => day1_parts
      | "2" => day2_parts
      | "3" => day3_parts
      | "4" => day4_parts
      | "5" => day5_parts
      | "6" => day6_parts
      | "7" => day7_parts
      | "8" => day8_parts
      | "9" => day9_parts
      | "10" => day10_parts
      | "11" => day11_parts
      | "12" => day12_parts
      | _ => []
    let result := (parts.getD (part.toNat! - 1) usage) input
    IO.println result
  | _ => IO.println (usage "")
