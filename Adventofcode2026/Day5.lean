module

import Std.Data.HashSet
open Std

def apply_button (v: Nat) (btn: String) : Nat :=
  match btn with
  | "[oct]" => (String.ofList (Nat.toDigits 8 v)).toNat!
  | "[bksp]" => v / 10
  | _ =>
      if btn.startsWith "[*" then
        v * ((btn.drop 2).dropEnd 1).toNat!
      else if btn.startsWith "[/" then
        v / ((btn.drop 2).dropEnd 1).toNat!
      else if btn.contains "->" then
        let f := ((btn.drop 1).take 1)
        let t := ((btn.drop 4).take 1)
        ((toString v).replace f t).toNat!
      else
        v * 10 + ((btn.drop 1).dropEnd 1).toNat!

def string_to_buttons (s: String) : List String :=
  (s.splitToList Char.isWhitespace).filter (fun x => x.startsWith "[")

def find_with_buttons (n: Nat) (btns: List String) : HashSet Nat :=
  if n < 1 then
    { 0 }
  else
    let sub := find_with_buttons (n-1) btns
    let ext := (btns.map (fun btn => sub.toList.map (fun x => apply_button x btn))).flatten
    HashSet.ofList ext

partial def extend_by_btn (s: HashSet Nat) (btns: List String) : HashSet Nat :=
  let new := (s.toList.map (fun s => btns.map (fun btn => apply_button s btn))).flatten.filter (fun x => x < 10000)
  let joined := s.insertMany new
  if joined.size <= s.size then
    joined
  else
    extend_by_btn joined btns

def part1 (input : String) : String :=
  let btns := string_to_buttons input
  let res := find_with_buttons 3 btns
  s!"{res.toList.sum}"

def part2 (input : String) : String :=
  let btns := string_to_buttons input
  let res := extend_by_btn {0} btns
  s!"{res.toList.sum}"

public def day5_parts : List (String -> String) := [part1, part2]
