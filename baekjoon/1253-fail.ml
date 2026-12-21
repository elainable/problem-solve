let () =
  Scanf.scanf " %d" (fun n ->
    let res = ref 0 in
    let all = Array.init n (fun _ -> Scanf.scanf " %d" (fun (x) -> x)) in
    Array.sort (fun a b -> Int.compare a b) all;

    (*
    어떻게 구현할껀가요?
    A 를 순회할껍니다 N^3 으로요 (2000 * 2000 = 4000000)
    3 개씩 잡아둘껍니다, 예를 들어서 [ 1, 2, 3 ] 이 있다면 앞에서부터 다 잡는거죠 (if N < 3 then, -1)
    *)
    for i = 0 to n - 1 do     (* 가장 큰 루프 단위 *)
      let f = all.(i) in      (* 더해서 찾아야하는 수*)
      let dirty = ref 0 in    (* 이 수가 좋은 수인지*)
      for j = 1 to i - 1 do   (* 그안에서 1번째 축 *)
        if !dirty = 0 then
          (
            let a = all.(j) in    (* 첫번째 축 수 *)
            for k = 0 to j - 1 do (* 그안에서 2번째 축 *)
              let b = all.(k) in  (* 두번째 축 수 *)
              if f = a + b then
              (
                dirty := 1;
                res := !res + 1
              )
            done;
          )
      done;
    done;

    print_int (!res)
  )