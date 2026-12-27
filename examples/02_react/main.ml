(* React features in four sections: a todo (form, keyed list, memo), tabs (useTransition,
   ViewTransition, Suspense, Fragment), cards (ViewTransition's share) and settings (lazy) *)

(* ===== model: types, effects and state. It only performs effects and does not know where things load from ===== *)

module Todo = struct
  type t = { id : int; title : string; completed : bool }
end

type tab = News | Usage

(* Load the tab content, and the render function of the settings view *)
type _ Effect.t +=
  | Load_tab : tab -> Uuu.El.html Effect.t
  | Load_settings : (string -> Uuu.El.html) Effect.t

let todos_atom = Uuu.atom []

(* The id of the next todo to add *)
let next_id_atom = Uuu.atom 1

(* The number of todos not completed yet *)
let remaining_atom =
  Uuu.read_atom (fun () ->
      List.length
        (List.filter (fun (todo : Todo.t) -> not todo.completed) (Uuu.get_atom todos_atom)))

(* Add a todo with the submitted text *)
let add_todo_atom =
  Uuu.write_atom (fun title ->
      let title = String.trim title in
      if title <> "" then (
        let id = Uuu.get_atom next_id_atom in
        Uuu.set_atom next_id_atom (`Update succ);
        Uuu.set_atom todos_atom
          (`Update (fun todos -> todos @ [ { Todo.id; title; completed = false } ]))))

let toggle_todo_atom =
  Uuu.write_atom (fun id ->
      Uuu.set_atom todos_atom
        (`Update
           (List.map (fun (todo : Todo.t) ->
                if todo.id = id then { todo with completed = not todo.completed } else todo))))

let remove_todo_atom =
  Uuu.write_atom (fun id ->
      Uuu.set_atom todos_atom (`Update (List.filter (fun (todo : Todo.t) -> todo.id <> id))))

(* The selected tab and its content (loaded each time the tab changes) *)
let tab_atom = Uuu.atom News

(* The transition that changes tabs (React's useTransition). tab_pending_atom is true while the next content loads *)
let tab_pending_atom, start_tab_transition = Uuu.transition ()
let tab_content_atom = Uuu.read_atom (fun () -> Effect.perform (Load_tab (Uuu.get_atom tab_atom)))

(* The cards in the list, and the id of the open card (None if none is open) *)
let cards = [ (1, "OCaml"); (2, "Eio"); (3, "Brr") ]
let opened_card_atom = Uuu.atom None
let settings_open_atom = Uuu.atom false

(* The settings view. Loaded the first time it renders *)
let settings_view = Uuu.El.lazy' (fun () -> Effect.perform Load_settings)

(* ===== handler: what the effects do. Here they only pretend to load (a real one would fetch, or load another JS file) ===== *)

(* Pretend the outside world is slow. Wait so loading shows *)
let slow () = Eio_brr.G.set_timeout ~ms:500

(* If cancelled while waiting (Cancelled), discontinue back to where the effect was performed *)
let with_fake_tabs f =
  match f () with
  | () -> ()
  | effect Load_tab tab, k -> (
      match
        slow ();
        let open Uuu in
        (* Return a heading and a paragraph without a wrapping element (React's Fragment) *)
        match tab with
        | News -> El.splice [ El.h3 [ El.txt "News" ]; El.p [ El.txt "A new version is out" ] ]
        | Usage -> El.splice [ El.h3 [ El.txt "Usage" ]; El.p [ El.txt "Click a tab" ] ]
      with
      | content -> Effect.Deep.continue k content
      | exception e -> Effect.Deep.discontinue k e)

let with_fake_loader f =
  match f () with
  | () -> ()
  | effect Load_settings, k -> (
      match
        slow ();
        fun name -> Uuu.El.p [ Uuu.El.txtf "Settings for %s" name ]
      with
      | settings_view -> Effect.Deep.continue k settings_view
      | exception e -> Effect.Deep.discontinue k e)

(* ===== view: the HTML of the whole page ===== *)

(* One todo. It is a top-level function, so El.memo skips re-rendering while the todo is unchanged *)
let todo_view (todo : Todo.t) =
  let open Uuu in
  El.li
    [
      El.input
        ~at:
          [
            At.type' "checkbox";
            At.if' todo.completed At.checked;
            At.on Brr.Ev.click (fun _ () -> Uuu.set_atom toggle_todo_atom todo.id);
          ]
        ();
      El.txt todo.title;
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom remove_todo_atom todo.id) ]
        [ El.txt "Delete" ];
    ]

(* A form (read the submitted values with FormData, clear it with reset) and a keyed list *)
let todos_view () =
  let open Uuu in
  El.section
    [
      El.h2 [ El.txt "todo" ];
      El.form
        ~at:
          [
            (* Stay on the page: prevent the default action while the submit event runs *)
            At.on Brr_io.Form.Ev.submit (fun ev ->
                Brr.Ev.prevent_default ev;
                (* Read the submitted values and clear the input (both as HTML forms do; read during the event) *)
                let form =
                  Brr_io.Form.of_el (Brr.El.of_jv (Brr.Ev.target_to_jv (Brr.Ev.current_target ev)))
                in
                let title =
                  match Brr_io.Form.Data.find (Brr_io.Form.Data.of_form form) (Jstr.v "title") with
                  | Some (`String title) -> Jstr.to_string title
                  | Some (`File _) | None -> ""
                in
                Brr_io.Form.reset form;
                fun () -> Uuu.set_atom add_todo_atom title);
          ]
        [ El.input ~at:[ At.type' "text"; At.name "title" ] (); El.button [ El.txt "Add" ] ];
      (* With keys, deleting or reordering todos does not recreate the other li elements.
         With memo, a change to one todo does not re-render the unchanged ones *)
      El.ul
        (List.map
           (fun (todo : Todo.t) -> El.key (string_of_int todo.id) (El.memo todo_view todo))
           (Uuu.get_atom todos_atom));
      El.p [ El.txtf "%d left" (Uuu.get_atom remaining_atom) ];
    ]

(* Tabs. They change inside a transition, so the previous content stays while the next loads, with
   a switching notice (loading shows only on the first render) *)
let tabs_view () =
  let open Uuu in
  let tab_button tab label =
    El.button
      ~at:
        [
          At.type' "button";
          At.v "aria-pressed" (string_of_bool (Uuu.get_atom tab_atom = tab));
          At.on Brr.Ev.click (fun _ () ->
              start_tab_transition (fun () ->
                  (* Make forward or back the transition type; the CSS in index.html picks the slide direction from it (React's addTransitionType) *)
                  Uuu.add_transition_type (if tab = Usage then "forward" else "back");
                  Uuu.set_atom tab_atom (`Value tab)));
        ]
      [ El.txt label ]
  in
  El.section
    [
      El.h2 [ El.txt "Tabs" ];
      tab_button News "News";
      tab_button Usage "Usage";
      (if Uuu.get_atom tab_pending_atom then El.span [ El.txt " Switching" ] else El.void);
      El.suspense
        ~fallback:(El.p [ El.txt "loading" ])
        ~error:(fun e -> El.p [ El.txt ("Failed to load: " ^ Printexc.to_string e) ])
        (fun () ->
          (* When a transition swaps the content, a view transition animates from the old content to the new (the CSS in index.html) *)
          El.view_transition ~default:"tab-content"
            (El.div ~at:[ At.class' "tab-content" ] [ Uuu.get_atom tab_content_atom ]));
    ]

(* Cards. A card in the list and the open card share a view transition name, so opening one inside
   a transition grows it from its place in the list (React's ViewTransition share; the CSS in index.html) *)
let cards_view () =
  let open Uuu in
  let card_transition id = El.view_transition ~name:(Printf.sprintf "card-%d" id) ~share:"card" in
  let open_card id = Uuu.start_transition (fun () -> Uuu.set_atom opened_card_atom (`Value id)) in
  El.section
    [
      El.h2 [ El.txt "Cards" ];
      (match Uuu.get_atom opened_card_atom with
      | None ->
          El.ul
            (List.map
               (fun (id, title) ->
                 El.key (string_of_int id)
                   (El.li
                      [
                        card_transition id
                          (El.button
                             ~at:
                               [
                                 At.class' "card";
                                 At.type' "button";
                                 At.on Brr.Ev.click (fun _ () -> open_card (Some id));
                               ]
                             [ El.txt title ]);
                      ]))
               cards)
      | Some id ->
          El.div
            [
              card_transition id (El.h3 ~at:[ At.class' "card" ] [ El.txt (List.assoc id cards) ]);
              El.button
                ~at:[ At.type' "button"; At.on Brr.Ev.click (fun _ () -> open_card None) ]
                [ El.txt "Back to list" ];
            ]);
    ]

(* Settings. Loaded only the first time they open, showing loading meanwhile *)
let settings_section_view () =
  let open Uuu in
  let settings_open = Uuu.get_atom settings_open_atom in
  El.section
    [
      El.h2 [ El.txt "Settings" ];
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom settings_open_atom (`Update not)) ]
        [ El.txt (if settings_open then "Close settings" else "Open settings") ];
      (if settings_open then
         (* When loading finishes, a view transition swaps loading for the settings (React's Suspense reveal) *)
         El.view_transition ~default:"settings"
         @@ El.suspense
              ~fallback:(El.p [ El.txt "loading" ])
              ~error:(fun e -> El.p [ El.txt ("Failed to load: " ^ Printexc.to_string e) ])
              (fun () -> settings_view "uuu")
       else El.void);
    ]

let view () =
  let open Uuu in
  El.main [ todos_view (); tabs_view (); cards_view (); settings_section_view () ]

(* ===== start. Nest the handlers with @@ ===== *)

let () = Uuu.run ~handler:(fun f -> with_fake_tabs @@ fun () -> with_fake_loader f) ~view ()
