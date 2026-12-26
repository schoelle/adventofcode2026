module

structure Vec where
  x: Int
  y: Int
  deriving Repr

def Vec.add (v1: Vec) (v2: Vec) : Vec :=
  {x := v1.x + v2.x, y := v1.y + v2.y}

def Vec.cw_rotate (v: Vec): Vec :=
  {x:=-v.y, y:=v.x}

def Vec.range (fr: Vec) (to: Vec) : List Vec :=
  let xrange := List.range' fr.x.toNat (to.x - fr.x).toNat
  let yrange := List.range' fr.y.toNat (to.y - fr.y).toNat
  (yrange.map (fun yy: Nat => (xrange.map (fun xx : Nat => Vec.mk xx yy)))).flatten

def Vec.rotations (n : Nat) : List Vec :=
  (List.range n).map (fun i: Nat => Vec.mk (n-i) i)

structure Map where
  content: Array (Array Char)
  width: Nat
  height: Nat
  deriving Repr

def Map.from_string (s: String) : Map :=
  let lines := (s.split Char.isWhitespace).toStringList.filter fun x => !x.isEmpty
  let width := lines[0]!.length
  let height := lines.length
  let content := (lines.map fun line => line.chars.toArray).toArray
  { content := content, width := width, height := height }

def Map.get (m: Map) (v: Vec) : Char :=
  if v.x < 0 || v.y < 0 then
    ' '
  else
    let row : Array Char := m.content.getD v.y.toNat ([].toArray)
    row.getD v.x.toNat ' '

def Map.isBox (m: Map) (r: Vec) (d: Vec) : Bool :=
  let p1 := r
  let p2 := p1.add d
  let p3 := p2.add d.cw_rotate
  let p4 := p3.add d.cw_rotate.cw_rotate
  (m.get p1 = '#') && (m.get p2 = '#') && (m.get p3 = '#') && (m.get p4 = '#')

def Map.countBoxFrom1 (m: Map) (r: Vec) : Nat :=
  if m.get r == ' ' then
    0
  else
    let seq := List.range' 1 (m.width-r.x.toNat-1)
    let res := seq.map fun i : Nat => (m.isBox r {x:=i, y:= 0})
    res.count true

def Map.countBoxFrom2 (m: Map) (r: Vec) : Nat :=
  if m.get r == ' ' then
    0
  else
    let seq := List.range' 1 (m.width-1)
    let res := seq.map fun i : Nat => (
      (Vec.rotations i).map (fun d : Vec => m.isBox r d)
      )
    res.flatten.count true

def Map.countBox1 (m: Map) : Nat :=
  let pos := Vec.range (Vec.mk 0 0) (Vec.mk m.width m.height)
  List.sum (pos.map (fun r: Vec => Map.countBoxFrom1 m r))

def Map.countBox2 (m: Map) : Nat :=
  let pos := Vec.range (Vec.mk 0 0) (Vec.mk m.width m.height)
  List.sum (pos.map (fun r: Vec => Map.countBoxFrom2 m r))

def part1 (input : String) : String :=
  let map := Map.from_string input
  s!"{map.countBox1}"

def part2 (input : String) : String :=
  let map := Map.from_string input
  s!"{map.countBox2}"

public def day3_parts : List (String -> String) := [part1, part2]
