let send ~url body =
  let abort = Brr.Abort.controller () in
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
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception (Jv.Error error as e) when Jv.Error.enum error = `Abort_error -> raise e
  | exception e -> Error (Printexc.to_string e)

let new_id () = Jv.to_string (Jv.call (Jv.get Jv.global "crypto") "randomUUID" [||])

(* The outbox in localStorage, under the URL, as a JSON list of [client, seq, envelope] *)
let outbox ~url =
  let storage = Brr_io.Storage.local Brr.G.window and key = Jstr.v ("uuu.net.outbox " ^ url) in
  let load () =
    match
      Option.map
        (fun s -> Yojson.Safe.from_string (Jstr.to_string s))
        (Brr_io.Storage.get_item storage key)
    with
    | Some (`List l) ->
        List.filter_map
          (function
            | `List [ `String client; `Int seq; `String e ] -> Some ({ Uuu_net.client; seq }, e)
            | _ -> None)
          l
    | _ | (exception Yojson.Json_error _) -> []
  in
  let store l =
    let json =
      `List
        (List.map
           (fun ({ Uuu_net.client; seq }, e) -> `List [ `String client; `Int seq; `String e ])
           l)
    in
    ignore (Brr_io.Storage.set_item storage key (Jstr.v (Yojson.Safe.to_string json)))
  in
  { Uuu_net.load; store }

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
