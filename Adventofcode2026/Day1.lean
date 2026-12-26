module

import Adventofcode2026.Shared

def natList (input : String) : List Nat :=
  let conv (v : String.Slice) : Nat := v.copy.toNat!
  input.lines.map conv |>.toList

def part1 (input : String) : String :=
  let numbers := natList input
  let occ := occurences numbers
  let sorted := occ.toArray.qsort (fun a b => a.2 > b.2)
  let sum := (sorted[0]!.1) * (sorted[1]!.1) * (sorted[2]!.1)
  s!"{sum}"

def part2 (input : String) : String :=
  let numbers := natList input
  let occ := occurences numbers
  let sorted := occ.toArray.qsort (fun a b => a.2 < b.2)
  let sum := (sorted[0]!.1) * (sorted[1]!.1) * (sorted[2]!.1)
  s!"{sum}"

public def day1_parts : List (String -> String) := [part1, part2]
