(* The guestbook's client: Spec.step in an atom. Its calls are done by the effect Call, so a handler decides how they
   travel (main.ml: fetch; test/: a simulated network) *)

(* The envelopes of Rpc.v *)
let net =
  Uuu_net.make ~ask:Spec.rpc_ask ~reply_to:Spec.rpc_reply_to ~query:Spec.rpc_query
    ~queried:Spec.rpc_queried

type _ Effect.t +=
  | Call : (Spec.job, Spec.reply, 'a) Uuu_net.call -> ('a, Uuu_net.error) result Effect.t

let perform call : Spec.cmd =
  match Effect.perform (Call call) with
  | Ok notes -> Got notes
  | Error (Refused e | Wrong_reply e | Server_error e | Unreachable e) -> Failed e

let guestbook_atom : (Spec.client, Spec.cmd, unit) Uuu.atom =
  Uuu.step_atom ~init:Spec.init ~step:Spec.step ~perform
