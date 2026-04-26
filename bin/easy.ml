let main () = begin
  let x = 5 in
  print_endline (string_of_int x)
end

let square x = x * x
let double x = x * 2
let triple x = x * 3

let is_even x = x mod 2 = 0
let is_odd x = not (is_even x)

let () = begin
  print_endline "OCaml is Fun";
  print_endline (string_of_int (square 7))
end

let sum x y = x + y

let abs_value x = if x > 0 then x else -x

let max2 x y = if x > y then x else y

(* let rec factorial x = if x = 1 then 1 else x * factorial(x - 1) *)
let rec factorial x = 
  match x with
  | 0 | 1 -> 1
  | _ -> x * factorial(x - 1)

(* let rec countdown x = if x != 0 then begin
  print_endline (string_of_int x);
  countdown(x - 1)
end *)
let rec countdown x = 
  match x with
  | 0 -> ()
  | _ -> begin
    print_endline (string_of_int x);
    countdown(x - 1)
  end

let rec sum_list (list : int list) = 
  match list with
  | [] -> 0
  | head :: tail -> head + sum_list(tail)

let rec length (list : int list) =
  match list with
  | [] -> 0
  | _ :: tail -> length(tail) + 1

let rec contains list target = 
  match list with
  | [] -> false
  | head :: tail -> if head = target then true else contains tail target

(* let rec increment_all list new_list = 
  match list with 
  | [] -> List.rev new_list
  | head :: tail -> increment_all tail (head + 1 :: new_list) *)
let rec increment_all list = 
  match list with 
  | [] -> []
  | head :: tail -> (head + 1) :: increment_all tail

(* let rec reverse list new_list = 
  match list with
  | [] -> new_list;
  | head :: tail -> reverse tail (head :: new_list) *)
let rec reverse list = 
  match list with
  | [] -> []
  | head :: tail -> reverse tail @ [head]

let fst_int (x, y) =
  match (x, y) with
  | (x, _) -> x

let snd_int (x, y) =
  match (x, y) with
  | (_, y) -> y

let describe_number x =
  match x with
  | _ when x < 0 -> "negative"
  | _ when x > 0 -> "positive"
  | _ -> "zero"

let clamp a b c _ =
  match a with
  | _ when a < b -> b
  | _ when a > c -> c
  | _ -> a