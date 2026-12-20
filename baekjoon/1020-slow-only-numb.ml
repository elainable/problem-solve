let line_nmap n =
  match n with
  | 1 -> 2
  | 2 -> 5
  | 3 -> 5
  | 7 -> 3
  | 8 -> 7
  | 9 -> 5
  | 0 -> 6
  | _ -> n

let n = ref 0

let rec square_10 k =
  if k = 0 then 1
  else 10 * square_10 (k - 1)

let digits k i =
  (k / square_10 (i - 1)) mod 10

let line_count n_data =
  let sum = ref 0 in
  for i = 1 to !n do
    sum := !sum + (line_nmap (digits n_data i))
  done;
  !sum

let () =
  Scanf.scanf "%s" (fun (a) -> 
    n := String.length a;
    let n_data = int_of_string a in
    let targ = (line_count (n_data)) in
    let curr = ref ((n_data + 1) mod square_10 !n) in
    let diff = ref 1 in

    while line_count !curr <> targ do
      curr := (!curr + 1) mod square_10 !n;
      diff := !diff + 1
    done;

    print_int !diff
  )