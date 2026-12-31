(* A guestbook whose client and server share a specification proved in Rocq, over a network that may lose and repeat
   messages. Load the notes and post more.
   - Rpc.v: the jobs, their replies, what they look like as JSON, and the server's serve. Proved there with Net.v:
     whatever the network does, each posted note is kept once and in order (the client sends one job at a time)
   - Spec.v: the client's step. Proved there: the client shows the notes the server had
   - guestbook_server.ml: the server (examples/serve.ml runs it with cohttp-eio: make serve)
   - guestbook_client.ml: the atom (Uuu.step_atom)
   - this file: a handler that sends the jobs by fetch until they are answered, and the screen *)

open Guestbook_client

(* ===== handler ===== *)

(* Send the call's job in an envelope until its reply comes. A cancellation goes back to perform *)
let with_server f =
  match f () with
  | () -> ()
  | effect Call call, k -> (
      match Uuu_net_fetch.call net ~url:"/06_net/api" call with
      | result -> Effect.Deep.continue k result
      | exception e -> Effect.Deep.discontinue k e)

(* ===== view ===== *)

let view () =
  let open Uuu in
  let state = get_atom guestbook_atom in
  El.section
    ([
       El.h1 [ El.txt "guestbook" ];
       El.ul
         (List.map
            (fun (e : Spec.entry) -> El.li [ El.txt (Printf.sprintf "%d. %s" e.no e.note) ])
            state.notes);
       El.form
         ~at:
           [
             (* Read the note and clear the input while the submit event runs, as 02_react does *)
             At.on Brr_io.Form.Ev.submit (fun ev ->
                 Brr.Ev.prevent_default ev;
                 let form =
                   Brr_io.Form.of_el (Brr.El.of_jv (Brr.Ev.target_to_jv (Brr.Ev.current_target ev)))
                 in
                 let note =
                   match Brr_io.Form.Data.find (Brr_io.Form.Data.of_form form) (Jstr.v "note") with
                   | Some (`String note) -> Jstr.to_string note
                   | Some (`File _) | None -> ""
                 in
                 Brr_io.Form.reset form;
                 fun () -> set_atom guestbook_atom (Spec.Post note));
           ]
         [
           El.input ~at:[ At.type' "text"; At.name "note" ] ();
           El.button ~at:[ At.if' (not (Spec.can_post state)) At.disabled ] [ El.txt "Post" ];
         ];
     ]
    @ match state.failed with Some e -> [ El.p [ El.txt ("failed: " ^ e) ] ] | None -> [])

(* ===== startup ===== *)

let () = Uuu.run ~handler:with_server ~view ()
