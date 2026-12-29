(* The atom of the shop. What happens is decided by Spec.step, proved in Spec.v and extracted as is, and Uuu.step_atom
   runs it: the state changes only by Spec.step, and the jobs it returns (Charge) are done by perform. This file only
   says how a job is done: perform Charge with the items, and turn how the payment ended into Paid or Declined. That is
   what test/ checks against Spec.step with qcheck-stm *)

exception Payment_declined of string

type item = Coffee | Bagel | Cake
type failure = Card_declined of string | Unexpected of string

(* Charge the items; the payment API answers with a receipt *)
type _ Effect.t += Charge : item list -> string Effect.t
type state = (item, string, failure) Spec.state
type cmd = (item, string, failure) Spec.cmd
type job = item Spec.job

let perform (Spec.Charge items) : cmd =
  match Effect.perform (Charge items) with
  | receipt -> Paid receipt
  | exception Payment_declined message -> Declined (Card_declined message)
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception e -> Declined (Unexpected (Printexc.to_string e))

(* The whole shop is the state of the specification. Setting a command steps it (and pays, for Checkout) *)
let shop_atom : (state, cmd, unit) Uuu.atom =
  Uuu.step_atom ~init:(Spec.init, []) ~step:Spec.step ~perform
