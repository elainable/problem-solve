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
  Scanf.scanf "%s" (fun a ->
    n := String.length a;
    let len = !n in
    let n_data = int_of_string a in
    let targ = line_count n_data in

    let dp = Array.make_matrix (len + 1) (7 * len + 1) false in
    dp.(0).(0) <- true;
    for r = 1 to len do
      for s = 0 to 7 * r do
        for d = 0 to 9 do
          let cost = line_nmap d in
          if s >= cost && dp.(r - 1).(s - cost) then
            dp.(r).(s) <- true
        done
      done
    done;

    let fill_min r need =
      let res = ref 0 in
      let left = ref need in
      for rem = r - 1 downto 0 do
        let d = ref 0 in
        while !left < line_nmap !d || not dp.(rem).(!left - line_nmap !d) do
          incr d
        done;
        res := !res * 10 + !d;
        left := !left - line_nmap !d
      done;
      !res
    in

    let found = ref (-1) in
    let i = ref 1 in
    while !found = -1 && !i <= len do
      let cur_d = digits n_data !i in
      let prefix_val = n_data / square_10 !i in
      let prefix_seg = ref 0 in
      for j = !i + 1 to len do
        prefix_seg := !prefix_seg + line_nmap (digits n_data j)
      done;

      let d = ref (cur_d + 1) in
      while !found = -1 && !d <= 9 do
        let need = targ - !prefix_seg - line_nmap !d in
        if need >= 0 && dp.(!i - 1).(need) then begin
          let nxt = (prefix_val * 10 + !d) * square_10 (!i - 1) + fill_min (!i - 1) need in
          found := nxt - n_data
        end;
        incr d
      done;
      incr i
    done;

    if !found <> -1 then
      print_int !found
    else
      print_int (square_10 len - n_data + fill_min len targ)
  )