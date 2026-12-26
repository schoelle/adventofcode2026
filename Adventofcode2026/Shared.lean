module

public import Std.Data.HashMap
open Std

public def occurences [BEq α] [Hashable α] (i : List α) : HashMap α Nat :=
  match i with
  | [] => {}
  | t :: ts =>
    let rest := occurences ts
    let rest' := rest.insertIfNew t 0
    rest'.modify t (fun x => x + 1)
