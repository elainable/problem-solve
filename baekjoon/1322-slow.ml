let rec main x y a k =
  if x + y = x lor y then
    if a + 1 = k then y
    else main x (y + 1) (a + 1) k
  else main x (y + 1) a k

let () =
  Scanf.scanf "%d %d" (fun x k -> 
    print_int(main x 1 0 k);
  )