(* The guestbook's server: Net.answer with Rpc.serve (proved in Rpc.v), keeping the server it returns.
   examples/serve.ml routes POST /06_net/api here. It runs in one domain and does not wait between reading and writing
   the server, so requests do not overwrite each other *)

let server : (string, Spec.entry list, Spec.reply) Spec.server ref = ref (Spec.start [])

let handle body =
  Uuu_net.answer
    (fun json ->
      let sv, reply = Spec.rpc_answer !server json in
      server := sv;
      reply)
    body
