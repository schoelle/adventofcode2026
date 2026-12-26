module

import Adventofcode2026.Shared

def wpOrder := "roygbv"

def wpToNat (c : Char) := (wpOrder.find c).offset.byteIdx

def wpDist (f: Char) (t: Char) :=
  (wpOrder.length + wpToNat t - wpToNat f - 1) % wpOrder.length + 1

def steps (input: List Char) (pos: Char) : Nat :=
  match input with
  | [] => 0
  | c :: rest => steps rest c + (wpDist pos c)

def part1 (input : String) : String :=
  let inp := input.trimAscii.copy.toList
  s!"{steps inp 'r'}"

def part2 (input : String) : String :=
  let occ := occurences (input.trimAscii.copy.toList)
  let cnt := ((wpOrder.toList.map fun c => "".pushn c (occ.getD c 0)).rotateLeft 1).reverse
  let inp := cnt.foldl (· ++ ·) ""
  part1 inp

public def day2_parts : List (String -> String) := [part1, part2]
