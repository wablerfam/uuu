type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | Text of string
  | List of json list
  | Object of (string * json) list

let rec to_yojson = function
  | Null -> `Null
  | Bool b -> `Bool b
  | Int n -> `Int n
  | Float f -> `Float f
  | Text s -> `String s
  | List l -> `List (List.map to_yojson l)
  | Object fields -> `Assoc (List.map (fun (k, v) -> (k, to_yojson v)) fields)

exception Not_json

let rec of_yojson = function
  | `Null -> Null
  | `Bool b -> Bool b
  | `Int n -> Int n
  | `Float f -> Float f
  | `String s -> Text s
  | `List l -> List (List.map of_yojson l)
  | `Assoc fields -> Object (List.map (fun (k, v) -> (k, of_yojson v)) fields)
  | _ -> raise Not_json

let to_string json = Yojson.Safe.to_string (to_yojson json)

let of_string s =
  match of_yojson (Yojson.Safe.from_string s) with
  | json -> Some json
  | exception (Not_json | Yojson.Json_error _) -> None

type id = { client : string; seq : int }

type ('job, 'reply) t = {
  ask : string -> int -> 'job -> json;
  reply_to : string -> int -> json -> 'reply option;
  query : 'job -> json option;
  queried : json -> 'reply option;
}

let make ~ask ~reply_to ~query ~queried = { ask; reply_to; query; queried }
let envelope t id job = to_string (t.ask id.client id.seq job)

type response = { status : int; body : string }

(* ===== the client ===== *)

let detail { status; body } =
  match Yojson.Safe.from_string body with
  | `Assoc fields -> (
      match List.assoc_opt "detail" fields with
      | Some (`String d) -> Printf.sprintf "%d: %s" status d
      | _ -> string_of_int status)
  | _ | (exception Yojson.Json_error _) -> string_of_int status

type error =
  | Refused of string
  | Wrong_reply of string
  | Server_error of string
  | Unreachable of string

type outbox = {
  load : unit -> (id * string) list;
  store : (id * string) list -> unit;
  drop : id * string -> error -> unit;
}

(* One call's: it has no envelopes before its own *)
let memory () =
  let l = ref [] in
  { load = (fun () -> !l); store = (fun q -> l := q); drop = (fun _ _ -> ()) }

(* The server got the envelope, and failed on it: a 5xx but those of a gateway or of a server not yet up *)
let failed status = status / 100 = 5 && not (List.mem status [ 502; 503; 504 ])

(* Sends an envelope until the reply to it comes, read by read, or tries times. A failure of the server is sent again
   up to 5 times *)
let deliver read ~send ~wait ?tries body =
  let rec go n failures delay =
    match send body with
    | Ok r when r.status / 100 = 4 -> Error (Refused (detail r))
    | Ok { status; body } when status / 100 = 2 -> (
        match Option.bind (of_string body) read with
        | Some reply -> Ok reply
        | None ->
            Error (Wrong_reply (Printf.sprintf "%d: the reply is not one to this call" status)))
    | Ok r when failed r.status ->
        if failures + 1 = 5 then Error (Server_error (detail r))
        else again n (failures + 1) delay (detail r)
    | Ok r -> again n failures delay (detail r)
    | Error e -> again n failures delay e
  and again n failures delay why =
    if Some n = tries then Error (Unreachable ("the server cannot be reached: " ^ why))
    else (
      wait delay;
      go (n + 1) failures (min (2 * delay) 3000))
  in
  go 1 0 100

type ('job, 'reply, 'a) call = 'job * ('reply -> 'a option)

(* As Net.v's browser, with its outbox (Net_outbox): the oldest envelope is sent until its reply comes and then taken
   out, until the outbox is empty or the oldest is mine (`Mine) *)
let flush t ~send ~wait ~outbox ?tries mine =
  (* Unless another page of the browser took it out first *)
  let take_out id' =
    let q = outbox.load () in
    match Net_outbox.oldest q with
    | Some (i, _) when i = id' -> outbox.store (Net_outbox.pop q)
    | _ -> ()
  in
  let rec go () =
    match Net_outbox.oldest (outbox.load ()) with
    | Some (id', body') when Some id' = mine -> `Mine (body', fun () -> take_out id')
    | Some (id', body') -> (
        match deliver (fun json -> t.reply_to id'.client id'.seq json) ~send ~wait ?tries body' with
        | Error (Unreachable why) -> `Unreachable why
        | Ok _ ->
            take_out id';
            go ()
        | Error e ->
            take_out id';
            outbox.drop (id', body') e;
            go ())
    | None -> `Empty
  in
  go ()

(* A job that only reads is sent as a query, after the envelopes left in the outbox (so it reads what they did).
   Another goes last in the outbox, and is sent when it is the oldest. Given up, the envelopes stay *)
let call t ~id ~send ~wait ?(outbox = memory ()) ?tries (job, of_reply) =
  let deliver read body = deliver read ~send ~wait ?tries body in
  match t.query job with
  | Some q -> (
      match flush t ~send ~wait ~outbox ?tries None with
      | `Unreachable why -> Error (Unreachable why)
      | `Mine _ | `Empty ->
          deliver (fun json -> Option.bind (t.queried json) of_reply) (to_string q))
  | None -> (
      let body = envelope t id job in
      outbox.store (Net_outbox.push (outbox.load ()) (id, body));
      let own json = Option.bind (t.reply_to id.client id.seq json) of_reply in
      match flush t ~send ~wait ~outbox ?tries (Some id) with
      | `Unreachable why -> Error (Unreachable why)
      | `Mine (body', take_out) -> (
          match deliver own body' with
          | Error (Unreachable _) as e -> e
          | reply ->
              take_out ();
              reply)
      (* Another page of the browser got its reply *)
      | `Empty -> deliver own body)

(* ===== the server ===== *)

type answered = Replied of json | Outdated | Unreadable

let problem status title detail =
  {
    status;
    body =
      Yojson.Safe.to_string
        (`Assoc [ ("title", `String title); ("status", `Int status); ("detail", `String detail) ]);
  }

let answer f body =
  match Option.map f (of_string body) with
  | Some (Replied reply) -> { status = 200; body = to_string reply }
  | Some Outdated -> problem 409 "Conflict" "a newer job of this client came first"
  | Some Unreadable | None ->
      problem 400 "Bad Request"
        "the body is not an envelope with a job, nor a query of a job that only reads"

let rec normal = function
  | Object fields -> Object (List.sort compare (List.map (fun (k, v) -> (k, normal v)) fields))
  | List l -> List (List.map normal l)
  | json -> json

let agree a b =
  a.status = b.status
  && (a.status / 100 <> 2
     || Option.map normal (of_string a.body) = Option.map normal (of_string b.body))

(* ===== a simulated network ===== *)

module Sim = struct
  type event =
    | Delivered of string
    | Lost of string
    | Reply_lost of string
    | Crashed of string
    | Failed of string

  exception Crash

  type net = {
    rng : Random.State.t;
    others : Random.State.t -> string option;
    crash : bool;
    fail : bool;
    answer : string -> response;
    mutable sent : string list;
    mutable failing : string list;
    mutable trace : event list;
  }

  let make ~seed ?(others = fun _ -> None) ?(crash = false) ?(fail = false) answer =
    {
      rng = Random.State.make [| seed |];
      others;
      crash;
      fail;
      answer;
      sent = [];
      failing = [];
      trace = [];
    }

  let deliver net body =
    net.trace <- Delivered body :: net.trace;
    net.answer body

  let one_in net n = Random.State.int net.rng n = 0

  let crash net body =
    if net.crash && one_in net 10 then (
      net.trace <- Crashed body :: net.trace;
      raise Crash)

  (* The server fails on a request it always fails on, having done it or not *)
  let respond net body =
    if List.mem body net.failing then (
      if Random.State.bool net.rng then ignore (deliver net body);
      net.trace <- Failed body :: net.trace;
      { status = 500; body = "{}" })
    else deliver net body

  let send net body =
    if net.fail && (not (List.mem body net.sent)) && one_in net 8 then
      net.failing <- body :: net.failing;
    net.sent <- body :: net.sent;
    for _ = 1 to Random.State.int net.rng 3 do
      if one_in net 2 then
        Option.iter
          (fun b ->
            net.sent <- b :: net.sent;
            ignore (deliver net b))
          (net.others net.rng)
      else
        ignore (deliver net (List.nth net.sent (Random.State.int net.rng (List.length net.sent))))
    done;
    crash net body;
    if one_in net 4 then (
      net.trace <- Lost body :: net.trace;
      Error "lost")
    else
      let response = respond net body in
      crash net body;
      if one_in net 4 then (
        net.trace <- Reply_lost body :: net.trace;
        Error "reply lost")
      else Ok response

  let trace net = List.rev net.trace
end
