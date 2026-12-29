(* A shop whose cart and checkout are proved in Rocq. Add items to the cart and pay; the payment API may decline.
   - Spec.v: the specification (the state and Spec.step) and what is proved about it, for example that a cart is
     never charged twice, that it cannot change while it is being paid, and that orders are never lost. make build
     checks the proofs and extracts spec.ml
   - shop.ml: the atom (Uuu.step_atom). The state is the specification's state, and each change is a Spec.step
   - shop_view.ml: prices and the screen
   - test/: qcheck-stm (Uuu_stm.Make_step) presses the buttons of the screen with a fake payment API, and checks the
     atom, the payments asked for and the buttons against Spec.step
   - this file: a fake payment API (it declines over the card limit) and startup *)

(* ===== handler ===== *)

let card_limit = 10

(* Receipts issued so far. Outside the handler, which is installed in each fiber *)
let receipts = ref 0

(* A fake payment API. Waits 300 ms, and declines over the card limit *)
let with_fake_payment f =
  match f () with
  | () -> ()
  | effect Shop.Charge items, k ->
      Eio_brr.G.set_timeout ~ms:300;
      if Shop_view.total items > card_limit then
        Effect.Deep.discontinue k (Shop.Payment_declined "over the card limit")
      else (
        incr receipts;
        Effect.Deep.continue k (Printf.sprintf "R-%03d" !receipts))

(* ===== startup ===== *)

let () = Uuu.run ~handler:with_fake_payment ~view:Shop_view.view ()
