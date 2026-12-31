(* Runs the client's atom (guestbook_client.ml) and the server (guestbook_server.ml) over a simulated network that loses
   requests and replies, delivers copies of earlier requests late, delivers other clients' notes, and stops the client
   while it sends (a closed page; a new client starts with the same outbox, as a reload does). Whatever it does, what
   Rpc.v and Spec.v prove must hold of the real code: the server is Rpc.posted_once's (each envelope's note kept once,
   in the order they first came, as each client sends one job at a time), each note posted is kept once and in order, and
   the client shows the first notes of the server. The same runs against a server written by hand, checked against
   Rpc.v on every request *)

open Guestbook_client

let rec prefix a b =
  match (a, b) with [], _ -> true | x :: a, y :: b -> x = y && prefix a b | _ :: _, [] -> false

(* Each in a is in b, as many times at most *)
let within a b =
  let count x l = List.length (List.filter (( = ) x) l) in
  List.for_all (fun x -> count x a <= count x b) a

(* How often a server failing on an envelope took it out, over all the runs *)
let server_errors = ref 0

(* Another client posts a note *)
let others =
  let n = ref 0 in
  fun rng ->
    if Random.State.bool rng then (
      incr n;
      Some
        (Uuu_net.envelope net
           { client = Printf.sprintf "other-%d" !n; seq = 1 }
           (Send (Printf.sprintf "other %d" !n))))
    else None

(* An outbox in memory, kept across the clients *)
let memory_outbox ?(dropped = ref []) () =
  let l = ref [] in
  {
    Uuu_net.load = (fun () -> !l);
    store = (fun q -> l := q);
    drop = (fun e why -> dropped := !dropped @ [ (e, why) ]);
  }

(* A server written by hand, as one in another language or over a database would be, with JSON of its own. With bug, it
   serves again an envelope older than its client's last *)
let by_hand ?(bug = false) () =
  let notes = ref [] and last = Hashtbl.create 8 in
  let respond status body = { Uuu_net.status; body } in
  fun body ->
    let job = function
      | `String "Load" -> Some None
      | `Assoc [ ("Send", `Assoc f) ] -> (
          match List.assoc_opt "note" f with Some (`String n) -> Some (Some n) | _ -> None)
      | _ -> None
    in
    let entries r =
      `List (List.mapi (fun i n -> `Assoc [ ("note", `String n); ("no", `Int (i + 1)) ]) r)
    in
    match Yojson.Safe.from_string body with
    | `Assoc [ ("query", `String "Load") ] ->
        respond 200 (Yojson.Safe.to_string (`Assoc [ ("reply", entries !notes) ]))
    | `Assoc l -> (
        match
          ( List.assoc_opt "client" l,
            List.assoc_opt "seq" l,
            Option.bind (List.assoc_opt "job" l) job )
        with
        | Some (`String c), Some (`Int n), Some note when n >= 0 -> (
            let replied r =
              respond 200
                (Yojson.Safe.to_string
                   (`Assoc [ ("reply", entries r); ("seq", `Int n); ("client", `String c) ]))
            in
            match Hashtbl.find_opt last c with
            | Some (m, r) when m = n -> replied r
            | Some (m, _) when n < m && not bug -> respond 409 "{}"
            | _ ->
                Option.iter (fun n -> notes := !notes @ [ n ]) note;
                Hashtbl.replace last c (n, !notes);
                replied !notes)
        | _ -> respond 400 "{}")
    | _ | (exception Yojson.Json_error _) -> respond 400 "{}"

(* Over the network to the server (Guestbook_server's, or one by hand checked against it) *)
let run ?by_hand ?(fail = false) seed posts =
  Guestbook_server.server := Spec.start [];
  let agreed = ref true in
  let answer =
    match by_hand with
    | None -> Guestbook_server.handle
    | Some server ->
        fun body ->
          let response = server body in
          if not (Uuu_net.agree (Guestbook_server.handle body) response) then agreed := false;
          response
  in
  let sim = Uuu_net.Sim.make ~seed ~others ~crash:true ~fail answer in
  (* The notes whose post got its reply *)
  let replied = ref [] in
  let outbox = memory_outbox () in
  let clients = ref 0 in
  (* A client: it posts notes until it stops, and returns the ones left and its state *)
  let client posts =
    incr clients;
    let name = Printf.sprintf "client-%d" !clients and seq = ref 0 in
    let crashed = ref false in
    let handler f =
      match f () with
      | () -> ()
      | effect Call call, k -> (
          incr seq;
          match
            Uuu_net.call net ~id:{ client = name; seq = !seq } ~send:(Uuu_net.Sim.send sim)
              ~wait:ignore ~outbox call
          with
          | result ->
              (match (fst call, result) with
              | Send n, Ok _ -> replied := !replied @ [ n ]
              | _, Error (Server_error _) -> incr server_errors
              | _ -> ());
              Effect.Deep.continue k result
          (* The page is gone: nothing after the job runs *)
          | exception Uuu_net.Sim.Crash -> crashed := true)
    in
    Uuu.with_store ~handler (Uuu.create_store ()) (fun () ->
        ignore (Uuu.get_atom guestbook_atom);
        Uuu.settle ();
        let rec go = function
          | posts when !crashed -> posts
          | [] -> []
          | note :: posts ->
              let (_ : unit -> unit) =
                Uuu.spawn (fun () -> Uuu.set_atom guestbook_atom (Spec.Post note))
              in
              Uuu.settle ();
              go posts
        in
        let left = go posts in
        (left, !crashed, Uuu.get_atom guestbook_atom))
  in
  (* New clients until one has posted all and not stopped *)
  let rec clients posts =
    match client posts with [], false, last -> last | left, _, _ -> clients left
  in
  let last = clients posts in
  let delivered =
    List.filter_map
      (function Uuu_net.Sim.Delivered body -> Uuu_net.of_string body | _ -> None)
      (Uuu_net.Sim.trace sim)
  in
  let store = !Guestbook_server.server.state and envelopes = Spec.rpc_envelopes delivered in
  (* Net.once of the real server. Rpc.posted_once too, unless the server failed on some: one taken out without being
     served, and coming later after newer ones, is not in order, and not served *)
  !agreed
  && store = Spec.numbered 0 (Spec.sent (Spec.fresh String.equal [] envelopes))
  && (fail
     || Spec.in_order String.equal [] envelopes
        && store = Spec.numbered 0 (Spec.sent (Spec.firsts String.equal [] envelopes)))
  &&
  let own =
    List.filter
      (fun n -> not (String.starts_with ~prefix:"other" n))
      (List.map (fun (e : Spec.entry) -> e.note) store)
  in
  (* When the server fails on some, those may be done or not, even later than newer ones (one a closed page left), but
     none twice, and each replied to is done *)
  (if fail then within own posts && within !replied own else own = posts)
  && (not last.busy) && prefix last.notes store

let posts =
  QCheck.(
    make Gen.(pair int (list_size (int_range 0 6) (map (Printf.sprintf "note %d") nat_small))))

let test =
  QCheck.Test.make ~count:300
    ~name:"06_net: over a faulty network, what Rpc.v and Spec.v prove holds" posts
    (fun (seed, posts) -> run seed posts)

let failing_test =
  QCheck.Test.make ~count:300
    ~name:
      "06_net: with a server failing on some envelopes, each note is kept once at most, in order"
    posts (fun (seed, posts) -> run ~fail:true seed posts)

let by_hand_test =
  QCheck.Test.make ~count:300 ~name:"06_net: a server written by hand answers as Rpc.v's" posts
    (fun (seed, posts) -> run ~by_hand:(by_hand ()) seed posts)

let () =
  Eio_brr.start @@ fun () ->
  let check ok name =
    print_endline ((if ok then "ok   " else "FAIL ") ^ name);
    ok
  in
  let bad =
    check
      ((Guestbook_server.handle {|{"client":"x","seq":1,"job":"nothing"}|}).status = 400)
      "the server answers only envelopes with a job"
  in
  (* The examples at the top of Rpc.v *)
  let examples =
    Guestbook_server.server := Spec.start [];
    let post = Uuu_net.envelope net { client = "c1"; seq = 1 } (Send "hello")
    and load = Option.map Uuu_net.to_string (Spec.rpc_query Load)
    and notes = {|[{"no":1,"note":"hello"}]|} in
    let ok body = { Uuu_net.status = 200; body } in
    check
      (post = {|{"client":"c1","seq":1,"job":{"Send":{"note":"hello"}}}|}
      && Guestbook_server.handle post = ok ({|{"client":"c1","seq":1,"reply":|} ^ notes ^ "}")
      && load = Some {|{"query":"Load"}|}
      && Guestbook_server.handle {|{"query":"Load"}|} = ok ({|{"reply":|} ^ notes ^ "}")
      && Spec.rpc_query (Send "x") = None
      && (Guestbook_server.handle {|{"query":{"Send":{"note":"x"}}}|}).status = 400
      && (Guestbook_server.handle (Uuu_net.envelope net { client = "c1"; seq = 2 } Load)).status
         = 200
      && (Guestbook_server.handle post).status = 409)
      "the examples at the top of Rpc.v, a 400 for a query of Send, and a 409 for an old envelope"
  in
  let unreadable =
    check
      (match
         Uuu_net.call net ~id:{ client = "c1"; seq = 1 }
           ~send:(fun _ ->
             Ok { Uuu_net.status = 200; body = {|{"client":"c1","seq":1,"reply":"?"}|} })
           ~wait:(fun _ -> failwith "sent again")
           Spec.load
       with
      | Error (Wrong_reply _) -> true
      | _ -> false)
      "a reply the client cannot read is Wrong_reply, not sent again"
  in
  let refused =
    check
      (match
         Uuu_net.call net ~id:{ client = "c1"; seq = 1 }
           ~send:(fun _ -> Ok { Uuu_net.status = 409; body = "{}" })
           ~wait:(fun _ -> failwith "sent again")
           Spec.load
       with
      | Error (Refused _) -> true
      | _ -> false)
      "a 4xx is Refused, not sent again"
  in
  let gave_up =
    Guestbook_server.server := Spec.start [];
    let outbox = memory_outbox () and down = ref true and tried = ref 0 in
    let send body =
      incr tried;
      if !down then Error "down" else Ok (Guestbook_server.handle body)
    in
    let call seq c =
      Uuu_net.call net ~id:{ client = "c2"; seq } ~send ~wait:ignore ~outbox ~tries:3 c
    in
    let first = call 1 (Spec.post "late") in
    let tries = !tried in
    down := false;
    check
      ((match first with Error (Unreachable _) -> true | _ -> false)
      && tries = 3
      && call 2 Spec.load = Ok [ { Spec.no = 1; note = "late" } ])
      "with tries, a server that cannot be reached is an error, and the next call sends the \
       envelope first"
  in
  (* The server fails on the first post every time: it is taken out after 5 tries, so the next goes on *)
  let failing =
    Guestbook_server.server := Spec.start [];
    let outbox = memory_outbox () in
    let send body =
      if body = Uuu_net.envelope net { client = "c3"; seq = 1 } (Send "bad") then
        Ok { Uuu_net.status = 500; body = "{}" }
      else Ok (Guestbook_server.handle body)
    in
    let call seq c = Uuu_net.call net ~id:{ client = "c3"; seq } ~send ~wait:ignore ~outbox c in
    check
      ((match call 1 (Spec.post "bad") with Error (Server_error _) -> true | _ -> false)
      && outbox.load () = []
      && call 2 (Spec.post "good") = Ok [ { Spec.no = 1; note = "good" } ])
      "a server failing on an envelope 5 times is a Server_error, and it is taken out"
  in
  (* An envelope a closed page left, which the server (of a new API) refuses: taken out, and told of *)
  let told =
    Guestbook_server.server := Spec.start [];
    let dropped = ref [] in
    let outbox = memory_outbox ~dropped () in
    let old = {|{"client":"c4","seq":1,"job":{"Post":"old"}}|} in
    outbox.store [ ({ client = "c4"; seq = 1 }, old) ];
    check
      (Uuu_net.call net ~id:{ client = "c5"; seq = 1 }
         ~send:(fun b -> Ok (Guestbook_server.handle b))
         ~wait:ignore ~outbox (Spec.post "new")
       = Ok [ { Spec.no = 1; note = "new" } ]
      && match !dropped with [ ((_, e), Uuu_net.Refused _) ] -> e = old | _ -> false)
      "an envelope of a closed page the server refuses is taken out, and dropped is told"
  in
  let found =
    check
      (List.exists
         (fun seed -> not (run ~by_hand:(by_hand ~bug:true ()) seed [ "a"; "b"; "c" ]))
         (List.init 100 Fun.id))
      "checked against Rpc.v, a server by hand that serves an old envelope again is found"
  in
  if
    QCheck_base_runner.run_tests [ test; failing_test; by_hand_test ] > 0
    || (not
          (check (!server_errors > 0)
             (Printf.sprintf "the server's failures took envelopes out (%d times)" !server_errors)))
    || not (bad && examples && unreadable && refused && gave_up && failing && told && found)
  then exit 1
