(** A client and a server over a network that may lose a message, deliver it again later, or deliver
    it after newer ones ([rocq/Net.v]). A client numbers its jobs and puts each in an envelope with
    its name and number, sending it until the reply comes back and only then the next; the server
    keeps each client's last number and reply, so a job is done at most once however often it is
    sent. What is sent and how it looks are in the app's [Rpc.v] (with [Net.v]'s schemas), extracted
    with it: here are JSON as text, the client's sending, the server's answer, and a simulated
    network to test the two against *)

(** {1 JSON} *)

type json =
  | Null
  | Bool of bool
  | Int of int  (** Rocq's [Z] *)
  | Float of float  (** Rocq's primitive float, written with a fraction ([12.0]) *)
  | Text of string
  | List of json list
  | Object of (string * json) list  (** [Net.v]'s [json], extracted *)

val to_string : json -> string

val of_string : string -> json option
(** None for what is not JSON, and for an integer too large for an OCaml int *)

(** {1 The client} *)

type id = { client : string; seq : int }
(** An envelope's: the client's name, and the number of the job, higher than the client's last *)

type ('job, 'reply) t

val make :
  ask:(string -> int -> 'job -> json) ->
  reply_to:(string -> int -> json -> 'reply option) ->
  query:('job -> json option) ->
  queried:(json -> 'reply option) ->
  ('job, 'reply) t
(** With the extracted [Net.ask], [Net.reply_to], [Net.query] and [Net.queried] of the app's schemas
*)

val envelope : ('job, _) t -> id -> 'job -> string

type response = { status : int; body : string }

type error =
  | Refused of string
      (** a 4xx, with the problem's detail: the server did not do the job (it cannot read the
          envelope, or it got a newer job of the client first: 409) *)
  | Wrong_reply of string
      (** a 2xx that is not the reply the call says (the server's API is not the client's): the job
          may have been done *)
  | Server_error of string
      (** a 5xx but 502, 503 and 504, 5 times: the server failed on the envelope, so it is taken out
          of the outbox (it would stop the ones after it); the job may have been done, or (an
          envelope a closed page left) be done later, after newer ones ([Net.v]) *)
  | Unreachable of string
      (** given up after [tries]: the envelope stays in the outbox, sent first by the next call, so
          the job may yet be done *)

type outbox = {
  load : unit -> (id * string) list;  (** the envelopes not yet answered, oldest first *)
  store : (id * string) list -> unit;
  drop : id * string -> error -> unit;
      (** an envelope of a call before (from a page closed) taken out without its reply, and why:
          its call is gone, so the app can learn of it only here (as after a new version of the API,
          whose server refuses the envelopes of the old one) *)
}
(** Where the client keeps the envelopes it has not got a reply to, so a client that starts again (a
    reload) sends them again with the same IDs: done at most once all the same *)

type ('job, 'reply, 'a) call = 'job * ('reply -> 'a option)
(** [Net.v]'s [call], extracted: a job, and what its reply says (for [Get_weather], the weather of a
    [Weather] reply) *)

val call :
  ('job, 'reply) t ->
  id:id ->
  send:(string -> (response, string) result) ->
  wait:(int -> unit) ->
  ?outbox:outbox ->
  ?tries:int ->
  ('job, 'reply, 'a) call ->
  ('a, error) result
(** [call t ~id ~send ~wait (job, of_reply)] sends a job that only reads as a query, once the
    envelopes left in [outbox] are answered (so it reads what they did; its [id] unused): any number
    of them may be sent at a time, and they are not kept. Another, it puts its envelope last in
    [outbox] (in memory if not given), and sends the oldest envelope there with [send] until its
    reply comes back, waiting [wait ms] between (100 ms, doubling up to 3 s), then the next, until
    the reply to [job], which it gives as [of_reply] says: the browser of [Net.v]'s [in_order_go],
    taking what [Net.reply_of] does. A 4xx is [Refused], a 2xx that [of_reply] cannot read
    [Wrong_reply], and a 5xx but 502, 503 and 504, sent again up to 5 times, [Server_error]: each
    takes the envelope out. Anything else (no response, 502, 503, 504) is sent again, or with
    [tries], up to [tries] times for each envelope and then [Unreachable] *)

(** {1 The server} *)

type answered = Replied of json | Outdated | Unreadable  (** [Net.v]'s [answered], extracted *)

val answer : (json -> answered) -> string -> response
(** [answer f body] replies to a request body with what [f] (the app's extracted [Net.answer])
    gives. An envelope older than its client's last is 409, and what is not JSON, or what [f] cannot
    read, 400: problems (RFC 9457) *)

val agree : response -> response -> bool
(** Whether two responses say the same: the same status, and for a 2xx the same JSON, in any order
    of fields. To check a server written by hand against the app's [Rpc.v]: send each request to it
    and to the extracted one, over [Sim] *)

(** {1 A simulated network} *)

module Sim : sig
  type event =
    | Delivered of string  (** the server got this request *)
    | Lost of string  (** a request lost on the way *)
    | Reply_lost of string  (** the server got it, but the reply was lost *)
    | Crashed of string  (** the client stopped while sending it *)
    | Failed of string  (** the server answered it 500, having done it (after [Delivered]) or not *)

  exception Crash

  type net

  val make :
    seed:int ->
    ?others:(Random.State.t -> string option) ->
    ?crash:bool ->
    ?fail:bool ->
    (string -> response) ->
    net
  (** A network to the server [answer], deciding by [seed] what it loses and delivers again. Before
      each request it may deliver copies of earlier ones (from this client or others) and requests
      of other clients ([others]). With [crash], a request may raise [Crash] before or after the
      server got it: the client stops there, as when its page is closed. With [fail], the server
      fails on some requests (one in 8) every time they come, answering 500 *)

  val send : net -> string -> (response, string) result
  val trace : net -> event list
end
