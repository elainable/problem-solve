let get_line_count n =
  match n with
  | 1 -> 2
  | 2 -> 5
  | 3 -> 5
  | 7 -> 3
  | 8 -> 7
  | 9 -> 5
  | 0 -> 6
  | _ -> n

let get_total_line s =
  let acc = ref 0 in
  for i = 0 to String.length s - 1 do
    acc := !acc + get_line_count (Char.code s.[i] - Char.code '0')
  done;
  !acc

let s_add s =
  let length = String.length s in
  let next_num = int_of_string s + 1 in
  if String.length (string_of_int(next_num)) > length then
    String.make length '0'
  else
    let zeros = String.make (length - String.length (string_of_int next_num)) '0' in
    zeros ^ string_of_int(next_num)

let rec main acc x s =
  let ns = s_add s in
  if x == get_total_line ns then acc
  else main (acc + 1) x ns

let () =
  Scanf.scanf "%s" (fun (s) ->
    print_int (main 1 (get_total_line(s)) s)
  );
