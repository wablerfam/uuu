(* React and Jotai features in a notes app (list, detail, edit and save). It uses every kind of Jotai atom:
   primitive atoms (draft_atom and others), a derived atom (count_atom), write-only atoms (save_atom and
   others), a read-write atom (selected_id_atom), async atoms (notes_atom, note_atom), onMount
   (elapsed_atom), per-ID atoms (note_atom) and refetching (refresh_atom).
   Editing starts from the form's initial values (value, the text inside textarea), and the submitted
   values are read with FormData *)

(* ===== model: types, effects and state. It only performs effects and does not know where data comes from ===== *)

(* The failure when fetching fails. The handler raises it, it fails the atom that read it, and
   El.suspense shows it in ~error (like an ErrorBoundary with Jotai) *)
exception Api_error of string

(* The failure when a save is rejected. It shows under the form so the user can fix the input, so it is returned as a value *)
type save_error = [ `Rejected of string ]

module Note = struct
  type t = { id : int; title : string; body : string }
end

type _ Effect.t +=
  | List_notes : Note.t list Effect.t
  | Find_note : int -> Note.t Effect.t
  | Save_note : Note.t -> (unit, save_error) result Effect.t

(* How many times data was refetched. The list and the notes read it, so bumping it refetches from the API *)
let refresh_atom = Uuu.atom 0

(* The list, and one note atom per ID (the same ID gives the same atom) *)
let notes_atom =
  Uuu.read_atom (fun () ->
      ignore (Uuu.get_atom refresh_atom);
      Effect.perform List_notes)

let note_atoms = Hashtbl.create 8

let note_atom id =
  match Hashtbl.find_opt note_atoms id with
  | Some note_atom -> note_atom
  | None ->
      let note_atom =
        Uuu.read_atom (fun () ->
            ignore (Uuu.get_atom refresh_atom);
            Effect.perform (Find_note id))
      in
      Hashtbl.replace note_atoms id note_atom;
      note_atom

(* The number of notes. It derives from an async atom, so its readers also wait while the list loads *)
let count_atom = Uuu.read_atom (fun () -> List.length (Uuu.get_atom notes_atom))

(* The note being edited (the form's initial values; None when not editing) *)
let draft_atom = Uuu.atom None

(* Whether a save is in progress, and the save failure *)
let saving_atom = Uuu.atom false
let save_error_atom = Uuu.atom None

(* The ID of the selected note. Reading gives the ID; writing selects the note and clears the edit and the failure *)
let selected_id_value_atom = Uuu.atom None

let selected_id_atom =
  Uuu.read_write_atom
    (fun () -> Uuu.get_atom selected_id_value_atom)
    (fun id ->
      Uuu.set_atom selected_id_value_atom (`Value (Some id));
      Uuu.set_atom draft_atom (`Value None);
      Uuu.set_atom save_error_atom (`Value None))

(* Seconds since editing started. Incremented every second only while the form is rendered (mounted) *)
let elapsed_atom = Uuu.atom 0

let () =
  Uuu.on_mount_atom elapsed_atom (fun () ->
      Uuu.set_atom elapsed_atom (`Value 0);
      while true do
        Eio_brr.G.set_timeout ~ms:1000;
        Uuu.set_atom elapsed_atom (`Update succ)
      done)

(* Start editing with the selected note as the draft *)
let edit_atom =
  Uuu.write_atom (fun () ->
      match Uuu.get_atom selected_id_atom with
      | Some id -> Uuu.set_atom draft_atom (`Value (Some (Uuu.get_atom (note_atom id))))
      | None -> ())

let cancel_atom =
  Uuu.write_atom (fun () ->
      Uuu.set_atom draft_atom (`Value None);
      Uuu.set_atom save_error_atom (`Value None))

(* Save with the title and body submitted from the form. saving_atom is true while saving, so it never saves twice.
   Another note may be selected and edited while saving, so when the save finishes, update the edit
   and the failure only if the same note is still being edited *)
let save_atom =
  Uuu.write_atom (fun (title, body) ->
      match Uuu.get_atom draft_atom with
      | Some (draft : Note.t) when not (Uuu.get_atom saving_atom) -> (
          let note = { draft with title; body } in
          Uuu.set_atom saving_atom (`Value true);
          Fun.protect ~finally:(fun () -> Uuu.set_atom saving_atom (`Value false)) @@ fun () ->
          let result = Effect.perform (Save_note note) in
          let editing =
            match Uuu.get_atom draft_atom with
            | Some (draft : Note.t) -> draft.id = note.id
            | None -> false
          in
          match result with
          | Ok () ->
              if editing then (
                Uuu.set_atom draft_atom (`Value None);
                Uuu.set_atom save_error_atom (`Value None));
              (* Keep the previous list and content while refetching *)
              Uuu.start_transition (fun () -> Uuu.set_atom refresh_atom (`Update succ))
          | Error (`Rejected message) ->
              if editing then Uuu.set_atom save_error_atom (`Value (Some message)))
      | _ -> ())

(* ===== handler: what the effects do. Here it fakes an in-memory API (a real one would use Eio_brr_io.Fetch) ===== *)

(* The notes inside the API. Handlers are installed per fiber, so they live outside the handler *)
let stored_notes =
  Stdlib.ref
    [
      { Note.id = 1; title = "Shopping"; body = "Milk and bread" };
      { Note.id = 2; title = "Reading list"; body = "Real World OCaml" };
    ]

(* Pretend the outside world is slow. Wait so loading shows *)
let slow () = Eio_brr.G.set_timeout ~ms:500

(* Failures (including Cancelled when cancelled while waiting) go back to where the effect was
   performed with discontinue. save_atom's Fun.protect runs and resets saving_atom, and if the
   exception escapes the model, uuu fails the atom (or drops the cancelled computation) *)
let with_memory_api f =
  match f () with
  | () -> ()
  | effect List_notes, k -> (
      match
        slow ();
        !stored_notes
      with
      | notes -> Effect.Deep.continue k notes
      | exception e -> Effect.Deep.discontinue k e)
  | effect Find_note id, k -> (
      match
        slow ();
        match List.find_opt (fun (note : Note.t) -> note.id = id) !stored_notes with
        | Some note -> note
        | None -> raise (Api_error (Printf.sprintf "note %d not found" id))
      with
      | note -> Effect.Deep.continue k note
      | exception e -> Effect.Deep.discontinue k e)
  | effect Save_note note, k -> (
      match
        slow ();
        if String.trim note.title = "" then Error (`Rejected "Title is empty")
        else (
          stored_notes :=
            List.map (fun (old : Note.t) -> if old.id = note.id then note else old) !stored_notes;
          Ok ())
      with
      | result -> Effect.Deep.continue k result
      | exception e -> Effect.Deep.discontinue k e)

(* ===== view: the HTML of the whole page ===== *)

(* What El.suspense shows when fetching fails *)
let error_view = function
  | Api_error message -> Uuu.El.p [ Uuu.El.txt message ]
  | e -> Uuu.El.p [ Uuu.El.txtf "Unexpected error: %s" (Printexc.to_string e) ]

(* The list. The previous list stays while refetching after a save (save_atom refetches inside start_transition) *)
let list_view () =
  let open Uuu in
  El.ul
    (List.map
       (fun (note : Note.t) ->
         El.key (string_of_int note.id)
           (El.li
              [
                El.button
                  ~at:
                    [
                      At.type' "button";
                      At.on Brr.Ev.click (fun _ () -> Uuu.set_atom selected_id_atom note.id);
                    ]
                  [ El.txt note.title ];
              ]))
       (Uuu.get_atom notes_atom))

let count_view () = Uuu.El.p [ Uuu.El.txtf "%d notes" (Uuu.get_atom count_atom) ]

(* The form that edits the draft. While saving, the whole fieldset is disabled (HTML's fieldset disabled) *)
let form_view (draft : Note.t) =
  let open Uuu in
  let saving = Uuu.get_atom saving_atom in
  El.form
    ~at:
      [
        (* Stay on the page: prevent the default action while the submit event runs *)
        At.on Brr_io.Form.Ev.submit (fun ev ->
            Brr.Ev.prevent_default ev;
            (* Read the submitted values (as HTML forms do; read during the event) *)
            let data =
              Brr_io.Form.Data.of_form
                (Brr_io.Form.of_el (Brr.El.of_jv (Brr.Ev.target_to_jv (Brr.Ev.current_target ev))))
            in
            let field name =
              match Brr_io.Form.Data.find data (Jstr.v name) with
              | Some (`String value) -> Jstr.to_string value
              | Some (`File _) | None -> ""
            in
            let title = field "title" in
            let body = field "body" in
            fun () -> Uuu.set_atom save_atom (title, body));
      ]
    [
      El.fieldset
        ~at:[ At.if' saving At.disabled ]
        [
          El.p
            [
              El.label ~at:[ At.for' "title" ] [ El.txt "Title" ];
              El.input
                ~at:[ At.id "title"; At.type' "text"; At.name "title"; At.value draft.title ]
                ();
            ];
          El.p
            [
              El.label ~at:[ At.for' "body" ] [ El.txt "Body" ];
              El.textarea ~at:[ At.id "body"; At.name "body" ] [ El.txt draft.body ];
            ];
          El.p [ El.txtf "Editing for %d s" (Uuu.get_atom elapsed_atom) ];
          El.button [ El.txt (if saving then "Saving" else "Save") ];
          El.button
            ~at:[ At.type' "button"; At.on Brr.Ev.click (fun _ () -> Uuu.set_atom cancel_atom ()) ]
            [ El.txt "Cancel" ];
        ];
      (match Uuu.get_atom save_error_atom with
      | Some message -> El.p [ El.txt message ]
      | None -> El.void);
    ]

(* The selected note. Shows the form while editing, otherwise the content *)
let detail_view id =
  let open Uuu in
  match Uuu.get_atom draft_atom with
  (* A separate form per note (a form's initial values are set when it is created, as in HTML) *)
  | Some draft -> El.key (string_of_int draft.id) (form_view draft)
  | None ->
      let note = Uuu.get_atom (note_atom id) in
      El.article
        [
          El.h2 [ El.txt note.title ];
          El.p [ El.txt note.body ];
          El.button
            ~at:[ At.type' "button"; At.on Brr.Ev.click (fun _ () -> Uuu.set_atom edit_atom ()) ]
            [ El.txt "Edit" ];
        ]

let view () =
  let open Uuu in
  El.main
    [
      El.h1 [ El.txt "Notes" ];
      El.nav
        [
          El.suspense ~fallback:(El.p [ El.txt "loading" ]) ~error:error_view count_view;
          El.suspense ~fallback:(El.p [ El.txt "loading" ]) ~error:error_view list_view;
        ];
      (match Uuu.get_atom selected_id_atom with
      | Some id ->
          El.suspense
            ~fallback:(El.p [ El.txt "loading" ])
            ~error:error_view
            (fun () -> detail_view id)
      | None -> El.p [ El.txt "Select a note" ]);
    ]

(* ===== start ===== *)

let () = Uuu.run ~handler:with_memory_api ~view ()
