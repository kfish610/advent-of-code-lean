import Batteries.Data.List.Basic
import Mathlib.Data.List.Monad

variable {α β : Type}

def test_data : List (List Int) := [
  [7, 6, 4, 2, 1],
  [1, 2, 7, 8, 9],
  [9, 7, 6, 2, 1],
  [1, 3, 2, 4, 5],
  [8, 6, 4, 4, 1],
  [1, 3, 6, 7, 9]
]

def run [ToString α] (f : List (List Int) → α): IO Unit :=
  open IO IO.FS in do
    let text  ← lines "./data/Day2/input.txt"
    let split := text.map (·.splitOn " ")
    let lists := split.map (·.map String.toInt!) |> Array.toList
    let sol   := f lists
    println sol

namespace First
  def pairValid (sign x y : Int)

  def isSafe (sign : Int) (list : List Int) : Bool :=
    match list with
    | [] | _ :: [] => True
    | x :: y :: [] =>
    | x :: xs@(y :: _) => isStrictSigned xs (Int.sign (x - y))

  def solve (lists : List (List Int)) : Nat :=
    lists.map (isSafe 0) |>
      List.map Bool.toNat |>
      List.sum

  #eval solve test_data
end First
