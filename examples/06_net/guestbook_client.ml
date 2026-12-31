(* The guestbook's client: Spec.step in an atom. The jobs are done by the effect Call, so a handler decides how they
   travel (main.ml: fetch; test/: a simulated network) *)

(* The envelopes of Api.v *)
let net = Uuu_net.make ~ask:Spec.api_ask ~reply_to:Spec.api_reply_to

type _ Effect.t += Call : Spec.job -> (Spec.reply, string) result Effect.t

let perform job : Spec.cmd =
  match Effect.perform (Call job) with Ok notes -> Got notes | Error e -> Failed e

let guestbook_atom : (Spec.client, Spec.cmd, unit) Uuu.atom =
  Uuu.step_atom ~init:Spec.init ~step:Spec.step ~perform
