module P6

/// From list 'l', find the element that appears most frequently in the list,
/// and return how many times it appears. If the input list is empty, return 0.

let rec frequentHelper (max : int) (l: list<'a>) (m: Map<'a, int>): int =
  match l with
  | [] -> max
  | head :: tail ->
    try
      let i = Map.find head m
      let m1 = Map.add head (i+1) m
      let t = Map.find head m1
      if (t > max) then frequentHelper t tail m1
      else frequentHelper max tail m1

    with
    | _ ->
      let m1 = Map.add head 1 m
      let t = Map.find head m1
      if (t > max) then frequentHelper t tail m1
      else frequentHelper max tail m1

let countMostFrequent (l: List<'a>) : int =
  frequentHelper 0 l Map.empty