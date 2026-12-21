let () =
  let n = Scanf.scanf " %d" Fun.id in
  let a = Array.init n (fun _ -> Scanf.scanf " %d" (fun (x) -> x)) in
  Array.sort (fun a b -> Int.compare b a) a;

  let rec find i =
    if i + 2 >= n then -1
    else if a.(i) < a.(i + 1) + a.(i + 2) then a.(i) + a.(i + 1) + a.(i + 2)
    else find (i + 1)
  in

  print_int (find 0)
