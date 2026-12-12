import Equiv.Sublang
open Equiv

def main : IO Unit := do
  let mut bad := 0
  for A in Ref.all do
    let t0 ← IO.monoMsNow
    let ok := Sublang.obligation A
    let t1 ← IO.monoMsNow
    if !ok then bad := bad + 1
    IO.println s!"{if ok then "ok  " else "FAIL"} {repr A} ({t1 - t0} ms)"
  IO.println s!"{bad} failing obligations"
