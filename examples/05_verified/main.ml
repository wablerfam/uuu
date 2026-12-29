(* A shop whose cart and checkout are proved in Rocq. Add items to the cart and pay; the payment API may decline.
   - Spec.v: the specification (the state and Spec.step) and what is proved about it, for example that a cart is
     never charged twice, that it cannot change while it is being paid, and that orders are never lost. make build
     checks the proofs and extracts spec.ml
   - shop.ml: the atoms. The state is the specification's state, and each change is a Spec.step
   - test/: qcheck-stm (uuu.stm) checks that shop.ml, run with a fake payment API, agrees with Spec.step
   - this file: prices, the screen, and a fake payment API (it declines over the card limit) *)

let name = function Shop.Coffee -> "coffee" | Bagel -> "bagel" | Cake -> "cake"
let price = function Shop.Coffee -> 3 | Bagel -> 2 | Cake -> 5
let total items = List.fold_left (fun sum item -> sum + price item) 0 items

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
      if total items > card_limit then
        Effect.Deep.discontinue k (Shop.Payment_declined "over the card limit")
      else (
        incr receipts;
        Effect.Deep.continue k (Printf.sprintf "R-%03d" !receipts))

(* ===== view ===== *)

let names items = String.concat ", " (List.map name items)

let view () =
  let open Uuu in
  let shop = get_atom Shop.shop_atom in
  El.div
    [
      El.h2 [ El.txt "Menu" ];
      El.ul
        (List.map
           (fun item ->
             El.li
               [
                 El.txtf "%s $%d " (name item) (price item);
                 El.button
                   ~at:
                     [
                       At.if' shop.paying At.disabled;
                       At.on Brr.Ev.click (fun _ () -> Shop.send (Add item));
                     ]
                   [ El.txt ("add " ^ name item) ];
               ])
           [ Shop.Coffee; Bagel; Cake ]);
      El.h2 [ El.txt "Cart" ];
      El.ul
        (List.mapi
           (fun n item ->
             El.li
               [
                 El.txtf "%s " (name item);
                 El.button
                   ~at:
                     [
                       At.if' shop.paying At.disabled;
                       At.on Brr.Ev.click (fun _ () -> Shop.send (Remove n));
                     ]
                   [ El.txt ("remove " ^ name item) ];
               ])
           shop.cart);
      El.p
        [
          El.button
            ~at:
              [
                At.if' (not (Spec.can_checkout shop)) At.disabled;
                At.on Brr.Ev.click (fun _ () -> set_atom Shop.checkout_atom ());
              ]
            [
              El.txt
                (if shop.paying then "paying..." else Printf.sprintf "pay $%d" (total shop.cart));
            ];
        ];
      (match shop.declined with
      | None -> El.void
      | Some (Card_declined message) -> El.p [ El.txt ("declined: " ^ message) ]
      | Some (Unexpected message) -> El.p [ El.txt ("unexpected error: " ^ message) ]);
      El.h2 [ El.txt "Orders" ];
      El.ul
        (List.mapi
           (fun n (items, receipt) ->
             El.li
               [
                 El.txtf "order %d: %s ($%d), receipt %s" (n + 1) (names items) (total items)
                   receipt;
               ])
           shop.orders);
    ]

(* ===== startup ===== *)

let () = Uuu.run ~handler:with_fake_payment ~view ()
