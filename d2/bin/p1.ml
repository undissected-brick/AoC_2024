open Base
open Stdio

let inputs = List.map ~f:(fun line -> List.map ~f:Int.of_string (String.split ~on:' ' line)) (In_channel.read_lines "input.txt")
let ascend = function
  | f::s::_ when f < s -> 1
  | f::s::_ when f > s -> -1
  | (_:int list) -> 0
let rec is_ascending ?scale:(scale=1) =
  function
  | [] -> 1
  | f::s::_ when (s-f)*scale > 3 -> 0
  | f::s::_ when (s-f)*scale < 1 -> 0
  | _::t -> is_ascending ~scale:scale t
let test_level list = 
  match ascend list with
  | 0 -> 0
  | x -> is_ascending ~scale:x list
let rec good_inputs ?acc:(acc=0) = function
  | [] -> acc
  | h::t -> good_inputs ~acc:(test_level h + acc) t
let answer = inputs |> good_inputs |> Int.to_string
