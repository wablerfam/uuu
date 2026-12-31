(* A request without a response by then is taken as lost, and sent again *)
let timeout = 10_000

let send ~url body =
  let abort = Brr.Abort.controller () in
  let timed_out = ref false in
  let timer =
    Brr.G.set_timeout ~ms:timeout (fun () ->
        timed_out := true;
        Brr.Abort.abort abort)
  in
  Fun.protect ~finally:(fun () -> Brr.G.stop_timer timer) @@ fun () ->
  let init =
    Brr_io.Fetch.Request.init ~method':(Jstr.v "POST")
      ~headers:
        (Brr_io.Fetch.Headers.of_assoc [ (Jstr.v "content-type", Jstr.v "application/json") ])
      ~body:(Brr_io.Fetch.Body.of_jstr (Jstr.v body))
      ~signal:(Brr.Abort.signal abort) ()
  in
  match
    let response = Eio_brr_io.Fetch.url ~abort ~init (Jstr.v url) in
    let body = Eio_brr_io.Fetch.Body.text ~abort (Brr_io.Fetch.Response.as_body response) in
    { Uuu_net.status = Brr_io.Fetch.Response.status response; body = Jstr.to_string body }
  with
  | response -> Ok response
  | exception Jv.Error error when !timed_out && Jv.Error.enum error = `Abort_error ->
      Error (Printf.sprintf "no response in %d ms" timeout)
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception (Jv.Error error as e) when Jv.Error.enum error = `Abort_error -> raise e
  | exception e -> Error (Printexc.to_string e)

let new_id () = Jv.to_string (Jv.call (Jv.get Jv.global "crypto") "randomUUID" [||])
let storage () = Brr_io.Storage.local Brr.G.window

let get key =
  match
    Option.map
      (fun s -> Yojson.Safe.from_string (Jstr.to_string s))
      (Brr_io.Storage.get_item (storage ()) (Jstr.v key))
  with
  | Some (`List l) -> l
  | _ | (exception Yojson.Json_error _) -> []

let set key l =
  ignore
    (Brr_io.Storage.set_item (storage ()) (Jstr.v key) (Jstr.v (Yojson.Safe.to_string (`List l))))

let message (Uuu_net.Refused m | Wrong_reply m | Server_error m | Unreachable m) = m

(* The outbox in localStorage, under the URL, as a JSON list of [client, seq, envelope], and the envelopes dropped as
   [envelope, why] *)
let outbox ~url =
  let key = "uuu.net.outbox " ^ url in
  let load () =
    List.filter_map
      (function
        | `List [ `String client; `Int seq; `String e ] -> Some ({ Uuu_net.client; seq }, e)
        | _ -> None)
      (get key)
  in
  let store l =
    set key
      (List.map
         (fun ({ Uuu_net.client; seq }, e) -> `List [ `String client; `Int seq; `String e ])
         l)
  in
  let drop (_, e) why =
    let key = "uuu.net.dropped " ^ url in
    set key (get key @ [ `List [ `String e; `String (message why) ] ])
  in
  { Uuu_net.load; store; drop }

let dropped ~url =
  let key = "uuu.net.dropped " ^ url in
  let l = get key in
  Brr_io.Storage.remove_item (storage ()) (Jstr.v key);
  List.filter_map (function `List [ `String e; `String why ] -> Some (e, why) | _ -> None) l

(* This page is a client: its name, and the number of its last job *)
let client = lazy (new_id ())
let seq = ref 0

let call t ~url ?tries c =
  incr seq;
  Uuu_net.call t
    ~id:{ client = Lazy.force client; seq = !seq }
    ~send:(send ~url)
    ~wait:(fun ms -> Eio_brr.G.set_timeout ~ms)
    ~outbox:(outbox ~url) ?tries c
