let flip f x y = f y x

let foldi f init lst =
  let rec aux i acc = function
    | [] -> acc
    | x :: xs -> aux (i + 1) (f i acc x) xs
  in
  aux 0 init lst
