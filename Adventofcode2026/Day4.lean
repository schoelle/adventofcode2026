module

def check_pattern (v: List Char) (c: Nat) (i: Nat) : Bool :=
  if i >= v.length then
    true
  else
    let j := i % c
    let a := v.getD i '?'
    let b := v.getD j '?'
    if b == '?' then
      check_pattern (v.set j a) c (i+1)
    else
      if a == '?' || a == b then
        check_pattern v c (i+1)
      else
        false

def find_min (s: String) : Nat :=
  let r : List Nat := List.range' 1 s.length
  let f : (Nat -> Bool):= fun i => check_pattern s.toList i 0
  (r.find? f).get!

def remove_whitespace (s : String) : String :=
  String.ofList (s.toList.filter (!·.isWhitespace))

def part1 (input : String) : String :=
  let lines : List String := input.lines.toStringList
  let res : Nat := (lines.map find_min).sum
  s!"{res}"

def part2 (input : String) : String :=
  let line : String := remove_whitespace input
  let res : Nat := find_min line
  s!"{res}"

public def day4_parts : List (String -> String) := [part1, part2]
