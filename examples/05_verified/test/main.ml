(* Checks the atoms of shop.ml with qcheck-stm (uuu.stm). Spec.step is proved in Spec.v; what is left is how shop.ml
   connects it to the outside world. So the real atoms run with a fake payment API that commands answer step by step,
   and after every command the shop must be what Spec.step says, and the carts sent to the payment API must be
   exactly the carts whose checkout was accepted (none charged twice, none with other items) *)

(* What the fake payment API answers a charge with *)
type reply = Approve of string | Decline of string | Crash
type cmd = Add of Shop.item | Remove of int | Checkout | Reply of reply

(* The shop, and the carts sent to the payment API, oldest first *)
type state = { shop : Shop.state; charged : Shop.item list list }

(* ===== printing ===== *)

let show_item = function Shop.Coffee -> "Coffee" | Bagel -> "Bagel" | Cake -> "Cake"
let show_items items = "[" ^ String.concat "; " (List.map show_item items) ^ "]"

let show_cmd = function
  | Add item -> "Add " ^ show_item item
  | Remove n -> Printf.sprintf "Remove %d" n
  | Checkout -> "Checkout"
  | Reply (Approve receipt) -> Printf.sprintf "Reply (Approve %S)" receipt
  | Reply (Decline message) -> Printf.sprintf "Reply (Decline %S)" message
  | Reply Crash -> "Reply Crash"

let show_failure = function
  | Shop.Card_declined message -> Printf.sprintf "Card_declined %S" message
  | Unexpected message -> Printf.sprintf "Unexpected %S" message

let show_state { shop; charged } =
  Printf.sprintf "{ cart = %s; paying = %b; orders = [%s]; declined = %s; charged = [%s] }"
    (show_items shop.cart) shop.paying
    (String.concat "; "
       (List.map (fun (items, receipt) -> show_items items ^ ", " ^ receipt) shop.orders))
    (match shop.declined with None -> "None" | Some failure -> show_failure failure)
    (String.concat "; " (List.map show_items charged))

(* ===== the test ===== *)

type env = { answers : reply Uuu_stm.Answers.t; sent : Shop.item list list ref }

module Shop_test = struct
  type nonrec cmd = cmd
  type nonrec state = state
  type nonrec env = env

  let show_cmd = show_cmd
  let show_state = show_state

  let arb_cmd _ =
    QCheck.make ~print:show_cmd
      QCheck.Gen.(
        oneof
          [
            map (fun item -> Add item) (oneof_list [ Shop.Coffee; Bagel; Cake ]);
            map (fun n -> Remove n) (int_range 0 2);
            return Checkout;
            map
              (fun reply -> Reply reply)
              (oneof_list [ Approve "R-1"; Approve "R-2"; Decline "over the card limit"; Crash ]);
          ])

  let init_state = { shop = Spec.init; charged = [] }

  (* Spec.step, with what shop.ml should send to the payment API and how it should turn the answer into a command *)
  let next_state cmd { shop; charged } =
    match cmd with
    | Add item -> { shop = Spec.step shop (Add item); charged }
    | Remove n -> { shop = Spec.step shop (Remove n); charged }
    | Checkout ->
        let charged = if Spec.can_checkout shop then charged @ [ shop.cart ] else charged in
        { shop = Spec.step shop Checkout; charged }
    | Reply reply ->
        let answer =
          match reply with
          | Approve receipt -> Spec.Paid receipt
          | Decline message -> Declined (Shop.Card_declined message)
          | Crash -> Declined (Shop.Unexpected (Printexc.to_string (Failure "crashed")))
        in
        { shop = Spec.step shop answer; charged }

  let precond _ _ = true
  let init_env () = { answers = Uuu_stm.Answers.create (); sent = ref [] }

  (* The fake payment API: records the cart, and waits until a Reply answers *)
  let handler env f =
    match f () with
    | () -> ()
    | effect Shop.Charge items, k -> (
        env.sent := !(env.sent) @ [ items ];
        match Uuu_stm.Answers.wait env.answers with
        | Approve receipt -> Effect.Deep.continue k receipt
        | Decline message -> Effect.Deep.discontinue k (Shop.Payment_declined message)
        | Crash -> Effect.Deep.discontinue k (Failure "crashed"))

  let run env = function
    | Add item -> Shop.send (Add item)
    | Remove n -> Shop.send (Remove n)
    | Checkout -> Uuu.set_atom Shop.checkout_atom ()
    | Reply reply -> Uuu_stm.Answers.answer env.answers reply

  (* The state of the atom is the specification's state, so it is compared as is *)
  let observe env = { shop = Uuu.get_atom Shop.shop_atom; charged = !(env.sent) }
end

module Test = Uuu_stm.Make (Shop_test)

let () =
  Eio_brr.start @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let failed =
    QCheck_base_runner.run_tests
      [ Test.agree_test ~sw ~count:500 ~name:"05_verified: shop.ml agrees with Spec.v" ]
  in
  if failed > 0 then exit 1
