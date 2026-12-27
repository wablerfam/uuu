(* Effects and handlers. The model only performs Find_account, and the handler decides where the
   account comes from. Here it swaps the API (fetching account<id>.txt) for a fake (open with ?fake).
   From an ID (a primitive atom) it fetches that account (a read atom per ID). Going back to an ID
   it already fetched does not fetch again *)

(* ===== model: types, effects and state. It only performs effects and does not know where data comes from ===== *)

(* The failure when fetching fails. The handler raises it, it fails the atom that read it, and
   El.suspense shows it in ~error (like an ErrorBoundary with Jotai) *)
exception Api_error of string

module Account = struct
  type t = { id : int; name : string }
end

(* The effect. The model continues with the value the handler passes to continue *)
type _ Effect.t += Find_account : int -> Account.t Effect.t

let account_id_atom = Uuu.atom 1

(* One account atom per ID. The same ID gives the same atom, so going back to an ID does not fetch again *)
let account_atoms = Hashtbl.create 8

let account_atom id =
  match Hashtbl.find_opt account_atoms id with
  | Some account_atom -> account_atom
  | None ->
      let account_atom = Uuu.read_atom (fun () -> Effect.perform (Find_account id)) in
      Hashtbl.replace account_atoms id account_atom;
      account_atom

(* Write-only atoms that change the ID *)
let previous_account_atom =
  Uuu.write_atom (fun () -> Uuu.set_atom account_id_atom (`Update (fun id -> max 1 (id - 1))))

let next_account_atom = Uuu.write_atom (fun () -> Uuu.set_atom account_id_atom (`Update succ))

(* ===== handler: what the effects do. Talks to the outside world. Both handlers take the same effect, so they swap without touching the model or the view ===== *)

(* The handler that fetches the account from the API (here account<id>.txt) *)
let with_api_account f =
  match f () with
  | result -> result
  | effect Find_account id, k -> (
      (* Pass an abort signal as eio_brr expects, so cancelling also aborts the fetch *)
      let abort = Brr.Abort.controller () in
      let init = Brr_io.Fetch.Request.init ~signal:(Brr.Abort.signal abort) () in
      (* Failures (including Cancelled when cancelled while waiting) go back to where the effect was
         performed with discontinue. The model's try and finally run, and if the exception escapes
         the model, uuu fails the atom (or drops the cancelled computation) *)
      match
        (* Pretend the outside world is slow. Wait 1 second so loading shows *)
        Eio_brr.G.set_timeout ~ms:1000;
        let response =
          Eio_brr_io.Fetch.url ~abort ~init (Jstr.v (Printf.sprintf "account%d.txt" id))
        in
        if not (Brr_io.Fetch.Response.ok response) then
          raise
            (Api_error
               (Printf.sprintf "account %d not found (status %d)" id
                  (Brr_io.Fetch.Response.status response)));
        let body = Brr_io.Fetch.Response.as_body response in
        { Account.id; name = Jstr.to_string (Eio_brr_io.Fetch.Body.text ~abort body) }
      with
      | account -> Effect.Deep.continue k account
      | exception e -> Effect.Deep.discontinue k e)

(* A fake API. Waits a little and returns without fetching (for tests, or before the API exists) *)
let with_fake_account f =
  match f () with
  | result -> result
  | effect Find_account id, k -> (
      match
        Eio_brr.G.set_timeout ~ms:200;
        if id <= 3 then { Account.id; name = Printf.sprintf "fake %d" id }
        else raise (Api_error (Printf.sprintf "account %d not found (fake)" id))
      with
      | account -> Effect.Deep.continue k account
      | exception e -> Effect.Deep.discontinue k e)

(* ===== view: the HTML of the whole page. It only renders fetched values; El.suspense's ~error shows failures ===== *)

let view () =
  let open Uuu in
  El.div
    [
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom previous_account_atom ()) ]
        [ El.txt "Previous" ];
      El.txtf " ID %d " (Uuu.get_atom account_id_atom);
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom next_account_atom ()) ]
        [ El.txt "Next" ];
      (* A separate suspense per ID. A failed suspense stays in error until it is recreated, so
         changing the ID recreates it and fetches again (like React's ErrorBoundary) *)
      El.key
        (string_of_int (Uuu.get_atom account_id_atom))
        (El.suspense
           ~fallback:(El.p [ El.txt "loading" ])
           ~error:(function
             | Api_error message -> El.p [ El.txt message ]
             | e -> El.p [ El.txt ("Unexpected error: " ^ Printexc.to_string e) ])
           (fun () ->
             let account = Uuu.get_atom (account_atom (Uuu.get_atom account_id_atom)) in
             El.p [ El.txtf "account %d: %s" account.id account.name ]));
    ]

(* ===== start. Pass the fake handler if the URL has ?fake, otherwise the API handler ===== *)

let () =
  let fake =
    Brr.Uri.Params.mem (Jstr.v "fake") (Brr.Uri.query_params (Brr.Window.location Brr.G.window))
  in
  Uuu.run ~handler:(if fake then with_fake_account else with_api_account) ~view ()
