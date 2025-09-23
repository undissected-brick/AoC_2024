open Base
open Stdio

let inputs =
  List.map
    ~f:(fun line -> 
      List.map ~f:Int.of_string (String.split ~on:' ' line))
    (In_channel.read_lines "input.txt")
;;

let good_change (x,y) ~asc = 
  let asc_multiplier = match asc with | true -> 1 | false -> -1 in
  let directional_difference = (y-x) * asc_multiplier in
  Int.between ~low:1 ~high:3 directional_difference

module List = struct 
  include List
  let without list ~n = 
  (* note that n is zero-indexed *)
    sub list ~pos:0 ~len:(n)
    @
    (sub list ~pos:(n+1) ~len:(length list - (n+1)))
  let produce_variations list = 
    let index_list = init ~f:Fn.id (length list) in
    map index_list ~f:(fun index -> without ~n:index list)
end

let is_valid = function
  | [] | [_] -> true
  | f::s::_ as list -> let asc = s > f in
  let rec valid_iter = function
    | [] | [_] -> true
    | f::(s::_ as tl) -> (match good_change (f,s) ~asc with | false -> false | true -> valid_iter tl)
  in
  valid_iter list

let answer = inputs
  |> List.map ~f:(List.produce_variations)
  |> List.map ~f:(List.map ~f:is_valid)
  |> List.map ~f:(List.reduce_exn ~f:(||))
  |> List.sum (module Int) ~f:(Bool.to_int)
  |> Int.to_string
