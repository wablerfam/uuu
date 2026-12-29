(* The atoms of the shop. What happens is decided by Spec.step, proved in Spec.v and extracted as is; this file only
   connects it to the outside world: when a step starts a payment it performs Charge with the cart, and it turns how
   the payment ended into Paid or Declined. The connection is what test/ checks against Spec.step with qcheck-stm *)

exception Payment_declined of string

type item = Coffee | Bagel | Cake
type failure = Card_declined of string | Unexpected of string

(* Charge the cart; the payment API answers with a receipt *)
type _ Effect.t += Charge : item list -> string Effect.t
type state = (item, string, failure) Spec.state

(* The whole shop is the state of the specification *)
let shop_atom : (state, state Uuu.set_state_action, unit) Uuu.atom = Uuu.atom Spec.init

(* Add and Remove need nothing from outside, so they are only a step *)
let send cmd = Uuu.set_atom shop_atom (`Update (fun shop -> Spec.step shop cmd))

(* Pressing pay. Reading the state and stepping it does not wait in between, so a press is never accepted twice *)
let checkout_atom =
  Uuu.write_atom (fun () ->
      let shop = Uuu.get_atom shop_atom in
      if Spec.can_checkout shop then (
        send Checkout;
        send
          (match Effect.perform (Charge shop.cart) with
          | receipt -> Paid receipt
          | exception Payment_declined message -> Declined (Card_declined message)
          | exception (Eio.Cancel.Cancelled _ as e) -> raise e
          | exception e -> Declined (Unexpected (Printexc.to_string e)))))
