namespace Algorithm

-- Returns the smallest index 'i' such that all elements before 'i' are less than x,
-- and all elements from 'i' onwards are greater than or equal to x.
def lowerBound (x : Int) (sorted_arr : Array Int) : Nat :=
  let rec go (low high : Nat) :=
    if low < high then
      let mid := (low + high) / 2
      if sorted_arr[mid]! < x then go (mid + 1) high else go low mid
    else low
  go 0 sorted_arr.size

-- Returns the smallest index 'i' such that all elements before 'i' are less than or equal to x,
-- and all elements from 'i' onwards are strictly greater than x.
def upperBound (x : Int) (sorted_arr : Array Int) : Nat :=
  let rec go (low high : Nat) :=
    if low < high then
      let mid := (low + high) / 2
      if sorted_arr[mid]! <= x then go (mid + 1) high else go low mid
    else low
  go 0 sorted_arr.size

-- Returns the index of the first occurrence of x in arr, if present; otherwise none.
def firstOccurrenceOpt (x : Int) (sorted_arr : Array Int) : Option Nat :=
  let idx := lowerBound x sorted_arr
  if idx < sorted_arr.size && sorted_arr[idx]! == x then
    some idx
  else
    none

-- Returns the index just *after* the last occurrence of x in arr, if present; otherwise none.
-- This index may be equal to arr.size if x is at the end.
def lastOccurrencePlusOneOpt (x : Int) (sorted_arr : Array Int) : Option Nat :=
  let idx := upperBound x sorted_arr
  if idx > 0 && sorted_arr[idx - 1]! == x then
    some idx
  else
    none

end Algorithm
