(* Checks the shop with qcheck-stm (Uuu_stm.Make_step). Spec.step is proved in Spec.v and Uuu.step_atom runs it; what
   is left is how the app connects it to the outside world and to the screen. So the test presses the buttons of the
   real screen (Uuu.render_tree and Uuu.fire), with a fake payment API that replies answer one by one. The model is
   Spec.step itself: after every command, the shop must be what Spec.step says, the payments waiting for a reply must be
   exactly the jobs Spec.step returned (none charged twice, none with other items), and each button must be disabled
   exactly when the specification says it cannot be used *)

(* What the fake payment API answers a charge with *)
type reply = Approve of string | Decline of string | Crash

(* Each button of the screen: its label, and whether it is disabled *)
type view = (string * bool) list

(* ===== printing ===== *)

let show_item = function Shop.Coffee -> "Coffee" | Bagel -> "Bagel" | Cake -> "Cake"
let show_items items = "[" ^ String.concat "; " (List.map show_item items) ^ "]"

let show_failure = function
  | Shop.Card_declined message -> Printf.sprintf "Card_declined %S" message
  | Unexpected message -> Printf.sprintf "Unexpected %S" message

let show_cmd : Shop.cmd -> string = function
  | Add item -> "Add " ^ show_item item
  | Remove n -> Printf.sprintf "Remove %d" n
  | Checkout -> "Checkout"
  | Paid receipt -> Printf.sprintf "Paid %S" receipt
  | Declined failure -> "Declined (" ^ show_failure failure ^ ")"

let show_reply = function
  | Approve receipt -> Printf.sprintf "Approve %S" receipt
  | Decline message -> Printf.sprintf "Decline %S" message
  | Crash -> "Crash"

let show_state (shop : Shop.state) =
  Printf.sprintf "{ cart = %s; paying = %b; orders = [%s]; declined = %s }" (show_items shop.cart)
    shop.paying
    (String.concat "; "
       (List.map (fun (items, receipt) -> show_items items ^ ", " ^ receipt) shop.orders))
    (match shop.declined with None -> "None" | Some failure -> show_failure failure)

let show_view view =
  "["
  ^ String.concat "; "
      (List.map
         (fun (label, disabled) -> Printf.sprintf "%S%s" label (if disabled then " x" else ""))
         view)
  ^ "]"

(* ===== the screen ===== *)

let rec text = function
  | Uuu.Tree_element { children; _ } -> String.concat "" (List.map text children)
  | Tree_text text | Tree_raw text -> text

(* The buttons of the screen, in order *)
let buttons () =
  let rec find = function
    | Uuu.Tree_element { tag = "button"; _ } as button -> [ button ]
    | Tree_element { children; _ } -> List.concat_map find children
    | Tree_text _ | Tree_raw _ -> []
  in
  List.concat_map find (Uuu.render_tree Shop_view.view)

let disabled = function Uuu.Tree_element { at; _ } -> List.mem_assoc "disabled" at | _ -> false

(* ===== the test ===== *)

module Shop_test = struct
  type state = Shop.state
  type cmd = Shop.cmd
  type job = Shop.job
  type nonrec reply = reply
  type nonrec view = view

  let state () = Uuu.get_atom Shop.shop_atom
  let init = (Spec.init, [])
  let step = Spec.step

  (* How Shop.perform should turn the payment API's answer into a command *)
  let answer _ = function
    | Approve receipt -> Spec.Paid receipt
    | Decline message -> Declined (Shop.Card_declined message)
    | Crash -> Declined (Shop.Unexpected (Printexc.to_string (Failure "crashed")))

  let arb_cmd _ =
    QCheck.make ~print:show_cmd
      QCheck.Gen.(
        oneof
          [
            map (fun item -> Spec.Add item) (oneof_list [ Shop.Coffee; Bagel; Cake ]);
            map (fun n -> Spec.Remove n) (int_range 0 2);
            return Spec.Checkout;
          ])

  let arb_reply =
    QCheck.make ~print:show_reply
      (QCheck.Gen.oneof_list [ Approve "R-1"; Approve "R-2"; Decline "over the card limit"; Crash ])

  (* There is a remove button for each item in the cart *)
  let precond cmd (shop : state) =
    match cmd with Spec.Remove n -> n < List.length shop.cart | _ -> true

  (* The fake payment API: each charge waits until a reply answers it *)
  let handler reply f =
    match f () with
    | () -> ()
    | effect Shop.Charge items, k -> (
        match reply (Spec.Charge items) with
        | Approve receipt -> Effect.Deep.continue k receipt
        | Decline message -> Effect.Deep.discontinue k (Shop.Payment_declined message)
        | Crash -> Effect.Deep.discontinue k (Failure "crashed"))

  (* Press the button, as the user does (a disabled button does nothing) *)
  (* Draw the screen once, and press the button of each command on it *)
  let run (cmds : cmd list) =
    let buttons = buttons () in
    let starts prefix = List.filter (fun b -> String.starts_with ~prefix (text b)) buttons in
    List.iter
      (fun cmd ->
        let button =
          match cmd with
          | Spec.Add item -> List.hd (starts ("add " ^ Shop_view.name item))
          | Remove n -> List.nth (starts "remove ") n
          | _ -> List.nth buttons (List.length buttons - 1)
        in
        Uuu.fire button "click")
      cmds

  let view () = List.map (fun button -> (text button, disabled button)) (buttons ())

  (* Adding and removing are disabled while paying, and paying when the specification cannot check out *)
  let expected_view (shop : state) =
    List.map (fun item -> ("add " ^ Shop_view.name item, shop.paying)) [ Shop.Coffee; Bagel; Cake ]
    @ List.map (fun item -> ("remove " ^ Shop_view.name item, shop.paying)) shop.cart
    @ [
        ( (if shop.paying then "paying..." else Printf.sprintf "pay $%d" (Shop_view.total shop.cart)),
          not (Spec.can_checkout shop) );
      ]

  let show_state = show_state
  let show_cmd = show_cmd
  let show_job (Spec.Charge items) = "Charge " ^ show_items items
  let show_view = show_view
end

module Test = Uuu_stm.Make_step (Shop_test)

let () =
  Eio_brr.start @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let failed =
    QCheck_base_runner.run_tests
      [ Test.agree_test ~sw ~count:500 ~name:"05_verified: the shop agrees with Spec.v" ]
  in
  if failed > 0 then exit 1
