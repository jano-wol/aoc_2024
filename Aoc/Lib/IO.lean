namespace IO

def parseInts (xs : List String) : List Int :=
  xs.foldl (fun acc s =>
    match s.toInt? with
    | some n => acc.concat n
    | none   => acc
  ) []

def lines (s : String) : List String := s.splitOn "\n" |>.reverse |>.dropWhile String.isEmpty |>.reverse
def words (s : String) : List String := s.split Char.isWhitespace |>.filter (not ∘ String.isEmpty)

end IO
