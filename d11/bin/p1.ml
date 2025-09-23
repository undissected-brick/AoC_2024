open Base
open Stdio

module Int_pair = struct
  type t = int * int [@@deriving sexp_of, hash, compare]
end

let memoize m f_norec =
  let tbl = Hashtbl.create m in
  let fref = ref (fun _ -> assert false) in
  let f x = Hashtbl.find_or_add tbl x ~default:(fun () -> f_norec !fref x) in
  fref := f;
  f
;;

let split_int_exn i =
  let f = Float.of_int i in
  let length = (Int.of_float (Float.log10 f)) + 1 in
  if length % 2 <> 0 then failwith "split_int was passed an integer of non-even length" else
  let divisor = Int.pow 10 (length/2) in
  (i/divisor,i%divisor)
;;

let test = lazy (2024 |> split_int_exn |> Int_pair.sexp_of_t |> Sexp.to_string |> print_endline)

let num_stones_norec: ((int * int) -> int) -> (int * int) -> int = 
  fun num_stones (blinks,stone) -> 
  let next stone = num_stones ((blinks-1),stone) in
  if blinks = 0 then
    1 
  else if stone = 0 then 
    next 1 
  else
    let str_stone = Int.to_string stone in
    let len = String.length str_stone in
    match len % 2 with
    | 0 -> let (first,second) = split_int_exn stone in next first + (next second)
    | _ -> next (stone * 2024)

let num_stones_rec = memoize (module Int_pair) num_stones_norec
(* let answer = lazy (print_endline (Int.to_string (num_stones_rec (25,125) + num_stones_rec (25,17) ))) *)
let answer = lazy ("475449 2599064 213 0 2 65 5755 51149" 
  |> String.split ~on:' ' 
  |> List.map ~f:(fun str -> num_stones_rec (75,Int.of_string str)) 
  |> List.reduce_exn ~f:(+)
  |> Int.to_string
  |> print_endline)
