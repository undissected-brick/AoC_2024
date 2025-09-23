open Base
open Stdio


let rec int_freq ?acc:(acc=0) ~find:find = function
  | [] -> acc
  | h::t when h=find -> int_freq ~acc:(acc+1) ~find:find t
  | _::t -> int_freq ~acc:acc ~find:find t

let (sum, dist) =
  let lines = List.map ~f:(fun elem -> 
    List.map ~f:Int.of_string (String.split ~on:'.' ((String.substr_replace_all ~pattern:"   " ~with_:"." elem)))) (In_channel.read_lines "input.txt") in
  let firsts = List.(sort ~compare:(fun x y -> if x > y then 1 else if x < y then -1 else 0) (map ~f:(fun i -> List.hd_exn i) lines)) in
  let seconds = List.(sort ~compare:(fun x y -> if x > y then 1 else if x < y then -1 else 0) (map ~f:(fun i -> List.nth_exn i 1) lines)) in
  (List.fold2_exn firsts seconds ~init:0 ~f:(fun acc f s -> acc + (Int.abs (f-s))),
  List.fold firsts ~init:0 ~f:(fun acc i -> acc + (int_freq ~find:i seconds * i)))
;;

let () = print_endline (Int.to_string sum)
let () = print_endline (Int.to_string dist)
