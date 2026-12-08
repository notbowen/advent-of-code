import Std.Data.HashMap

def countOcc (m : Std.HashMap Int Int) (v : Int) : Std.HashMap Int Int :=
  let (_, m) := m.containsThenInsertIfNew v 0
  m.modify v (Int.add 1)

def rmul (a : Int × Int) (b : Int) : Int :=
  a.1 * b

def main : IO Unit := do
  let content ← IO.FS.readFile "input.txt"
  let content := (content.trimAscii).copy.splitOn "\n" |> List.map String.toInt!

  let counts := content.foldl countOcc (Std.HashMap.emptyWithCapacity 2048)
  let sorted := counts.toArray.qsort (fun a b => a.2 < b.2)

  let out := (sorted.take 3).foldr rmul 1
  IO.println out

