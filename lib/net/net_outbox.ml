
(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)

(** val push : 'a1 list -> 'a1 -> 'a1 list **)

let push q e =
  app q (e :: [])

(** val oldest : 'a1 list -> 'a1 option **)

let oldest = function
| [] -> None
| e :: _ -> Some e

(** val pop : 'a1 list -> 'a1 list **)

let pop = function
| [] -> []
| _ :: q0 -> q0
