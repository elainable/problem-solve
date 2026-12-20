(*

5     2
101   010

5     18
00101 10010 

bit masking 을 해야합니다
왜냐 더하기를 했다 -> 이진수에서 올림이 되었다
= bit or 한거랑 다르다
*)

let x = ref 0
let a = ref 0
let y = ref 0
let k = ref 0

(* 1. 빈 자리들을 얻는다 *)

let is_binary_zero_pos p =
  (!x land (1 lsl p) = 0) && (!y land (1 lsl p) = 0)

let rec iter_binary_zeros i =
  if !a = !k then !y
  else if is_binary_zero_pos i then
    (
      a := !a + 1;

      if !y < (1 lsl i) then
      (
        y := 1 lsl i;
        iter_binary_zeros 0
      )
      else
      (
        y := !y lor (1 lsl i);
        iter_binary_zeros (i + 1)
      )
    )
  else iter_binary_zeros (i + 1)

let () =
  Scanf.scanf "%d %d" (fun ix ik -> 
    x := ix;
    k := ik;
    print_int(iter_binary_zeros 0);
  )