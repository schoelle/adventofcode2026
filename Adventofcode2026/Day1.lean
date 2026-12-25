import Std.Data.HashMap
open Std

def natList (input : String) : List Nat :=
  let conv (v : String.Slice) : Nat := v.copy.toNat!
  input.lines.map conv |>.toList

def occurences (i : List Nat) : HashMap Nat Nat :=
  match i with
  | [] => {}
  | t :: ts =>
    let rest := occurences ts
    let rest' := rest.insertIfNew t 0
    rest'.modify t (fun x => x + 1)

def day1_part1 (input : String) : String :=
  let numbers := natList input
  let occ := occurences numbers
  let sorted := occ.toArray.qsort (fun a b => a.2 > b.2)
  let sum := (sorted[0]!.1) * (sorted[1]!.1) * (sorted[2]!.1)
  s!"{sum}"

def day1_part2 (input : String) : String :=
  let numbers := natList input
  let occ := occurences numbers
  let sorted := occ.toArray.qsort (fun a b => a.2 < b.2)
  let sum := (sorted[0]!.1) * (sorted[1]!.1) * (sorted[2]!.1)
  s!"{sum}"

def day1_parts : List (String -> String) := [day1_part1, day1_part2]
