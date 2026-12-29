(* The screen of the shop: prices, and the view. Every button sets a command on Shop.shop_atom, and whether it can be
   pressed comes from the specification (Spec.can_checkout, paying). test/ draws it with Uuu.render_tree and presses its
   buttons with Uuu.fire *)

let name = function Shop.Coffee -> "coffee" | Bagel -> "bagel" | Cake -> "cake"
let price = function Shop.Coffee -> 3 | Bagel -> 2 | Cake -> 5
let total items = List.fold_left (fun sum item -> sum + price item) 0 items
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
                       At.on Brr.Ev.click (fun _ () -> set_atom Shop.shop_atom (Add item));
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
                       At.on Brr.Ev.click (fun _ () -> set_atom Shop.shop_atom (Remove n));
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
                At.on Brr.Ev.click (fun _ () -> set_atom Shop.shop_atom Checkout);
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
      (* Order n is row n (El.indexed); Spec.orders_kept proves each stays the same row *)
      El.ul
        (El.indexed
           (fun n (items, receipt) ->
             El.li
               [
                 El.txtf "order %d: %s ($%d), receipt %s" (n + 1) (names items) (total items)
                   receipt;
               ])
           shop.orders);
    ]
