(* A page for measuring rendering performance. The same table and operations as js-framework-benchmark (create, replace, partial update, select, swap, remove, append, clear).
   perf/browser.mjs presses them and measures the time until rendering finishes *)

(* ===== model: types and state ===== *)

module Row = struct
  type t = { id : int; label : string }
end

let adjectives =
  [|
    "pretty";
    "large";
    "big";
    "small";
    "tall";
    "short";
    "long";
    "handsome";
    "plain";
    "quaint";
    "clean";
    "elegant";
    "easy";
    "angry";
    "crazy";
    "helpful";
    "mushy";
    "odd";
    "unsightly";
    "adorable";
    "important";
    "inexpensive";
    "cheap";
    "expensive";
    "fancy";
  |]

let colours =
  [|
    "red"; "yellow"; "blue"; "green"; "pink"; "brown"; "purple"; "brown"; "white"; "black"; "orange";
  |]

let nouns =
  [|
    "table";
    "chair";
    "house";
    "bbq";
    "desk";
    "car";
    "pony";
    "cookie";
    "sandwich";
    "burger";
    "pizza";
    "mouse";
    "keyboard";
  |]

(* Makes labels with a seeded random generator, so every run gets the same sequence *)
let random = Random.State.make [| 0 |]
let pick words = words.(Random.State.int random (Array.length words))
let rows_atom = Uuu.atom []
let next_id_atom = Uuu.atom 1
let selected_atom = Uuu.atom 0

(* Creates n rows *)
let build_atom =
  Uuu.write_atom (fun n ->
      let first = Uuu.get_atom next_id_atom in
      Uuu.set_atom next_id_atom (`Value (first + n));
      List.init n (fun i ->
          {
            Row.id = first + i;
            label = String.concat " " [ pick adjectives; pick colours; pick nouns ];
          }))

(* Replaces all rows with n rows *)
let run_atom =
  Uuu.write_atom (fun n ->
      Uuu.set_atom selected_atom (`Value 0);
      Uuu.set_atom rows_atom (`Value (Uuu.set_atom build_atom n)))

let add_atom =
  Uuu.write_atom (fun () ->
      let rows = Uuu.set_atom build_atom 1_000 in
      Uuu.set_atom rows_atom (`Update (fun old -> old @ rows)))

(* Appends " !!!" to the label of every 10th row *)
let update_atom =
  Uuu.write_atom (fun () ->
      Uuu.set_atom rows_atom
        (`Update
           (List.mapi (fun i (row : Row.t) ->
                if i mod 10 = 0 then { row with label = row.label ^ " !!!" } else row))))

let clear_atom =
  Uuu.write_atom (fun () ->
      Uuu.set_atom selected_atom (`Value 0);
      Uuu.set_atom rows_atom (`Value []))

(* Swaps rows 2 and 999 *)
let swap_rows_atom =
  Uuu.write_atom (fun () ->
      Uuu.set_atom rows_atom
        (`Update
           (fun rows ->
             if List.length rows > 998 then
               let second = List.nth rows 1 and last = List.nth rows 998 in
               List.mapi (fun i row -> if i = 1 then last else if i = 998 then second else row) rows
             else rows)))

let remove_atom =
  Uuu.write_atom (fun id ->
      Uuu.set_atom rows_atom (`Update (List.filter (fun (row : Row.t) -> row.id <> id))))

(* ===== view: HTML of the whole page ===== *)

(* One row. A top-level function, so El.memo skips re-rendering unless the row or its selection changes *)
let row_view ((row : Row.t), selected) =
  let open Uuu in
  El.tr
    ~at:[ At.if' selected (At.class' "danger") ]
    [
      El.td [ El.txt (string_of_int row.id) ];
      El.td
        [
          El.a
            ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom selected_atom (`Value row.id)) ]
            [ El.txt row.label ];
        ];
      El.td
        [
          El.a
            ~at:
              [
                At.class' "remove"; At.on Brr.Ev.click (fun _ () -> Uuu.set_atom remove_atom row.id);
              ]
            [ El.txt "x" ];
        ];
    ]

let button id label write =
  let open Uuu in
  El.button
    ~at:[ At.id id; At.type' "button"; At.on Brr.Ev.click (fun _ () -> write ()) ]
    [ El.txt label ]

let view () =
  let open Uuu in
  let selected = Uuu.get_atom selected_atom in
  El.main
    [
      button "run" "Create 1,000 rows" (fun () -> Uuu.set_atom run_atom 1_000);
      button "runlots" "Create 10,000 rows" (fun () -> Uuu.set_atom run_atom 10_000);
      button "add" "Append 1,000 rows" (fun () -> Uuu.set_atom add_atom ());
      button "update" "Update every 10th row" (fun () -> Uuu.set_atom update_atom ());
      button "clear" "Clear" (fun () -> Uuu.set_atom clear_atom ());
      button "swaprows" "Swap rows" (fun () -> Uuu.set_atom swap_rows_atom ());
      El.table
        [
          El.tbody
            (List.map
               (fun (row : Row.t) ->
                 El.key (string_of_int row.id) (El.memo row_view (row, row.id = selected)))
               (Uuu.get_atom rows_atom));
        ];
    ]

(* ===== start ===== *)

let () = Uuu.run ~view ()
