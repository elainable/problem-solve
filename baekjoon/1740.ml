let rec square_3 n =
  if n <= 0 then 1
  else 3 * (square_3 (n - 1))

let rec main n i r =
  if (n lsr i) = 0 then r
  else
    if ((n lsr i) land 1) = 1 then
      main n (i + 1) (r + (square_3 i))
    else
      main n (i + 1) r

let () =
  Scanf.scanf "%d" (fun n -> 
    print_int(main n 0 0)
  )