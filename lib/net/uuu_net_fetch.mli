(** The client's call, by fetch *)

val call :
  ('job, 'reply) Uuu_net.t ->
  url:string ->
  ?tries:int ->
  ('job, 'reply, 'a) Uuu_net.call ->
  ('a, Uuu_net.error) result
(** [Uuu_net.call] as this page (a name from [crypto.randomUUID], and its jobs numbered from 1), one
    call at a time but for queries, POSTing to [url], waiting with a timer, and keeping the outbox
    in localStorage (so the envelopes of a closed page are sent by the next one). A request without
    a response in 10 s is taken as lost. A cancellation is raised again (so a handler can
    [discontinue] with it), and stops the request *)

val dropped : url:string -> (string * string) list
(** The envelopes of closed pages taken out without their reply ([Uuu_net.outbox]'s [drop]), oldest
    first, with why: each is given once *)
