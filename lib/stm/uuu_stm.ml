(* qcheck-stm tests of atoms: each command runs as an event action in a store kept open per test, and after it settles
   the atoms are compared with the model *)

module Answers = struct
  type 'a t = 'a Eio.Promise.u Queue.t

  let create () = Queue.create ()

  let wait answers =
    let answer, resolver = Eio.Promise.create () in
    Queue.push resolver answers;
    Eio.Promise.await answer

  let answer answers value =
    match Queue.take_opt answers with
    | Some resolver -> Eio.Promise.resolve resolver value
    | None -> ()

  let waiting = Queue.length
end

(* One store kept open for a sequence of commands. with_store stops the fibers started inside it when f returns, but
   qcheck-stm runs each command on its own. So the store stays open in its own fiber, which runs the requests sent to it *)
module Session = struct
  type t = { requests : (unit -> unit) option Eio.Stream.t; closed : unit Eio.Promise.t }

  let open_ ~sw handler =
    let requests = Eio.Stream.create 0 in
    let closed, close = Eio.Promise.create () in
    Eio.Fiber.fork ~sw (fun () ->
        Fun.protect ~finally:(fun () -> Eio.Promise.resolve close ()) @@ fun () ->
        Uuu.with_store ~handler (Uuu.create_store ()) (fun () ->
            let rec serve () =
              match Eio.Stream.take requests with
              | None -> ()
              | Some request ->
                  request ();
                  serve ()
            in
            serve ()));
    { requests; closed }

  (* Run f inside the store *)
  let inside session f =
    let result, resolver = Eio.Promise.create () in
    Eio.Stream.add session.requests
      (Some
         (fun () ->
           Eio.Promise.resolve resolver
             (match f () with value -> Ok value | exception e -> Error e)));
    match Eio.Promise.await result with Ok value -> value | Error e -> raise e

  let close session =
    Eio.Stream.add session.requests None;
    Eio.Promise.await session.closed

  (* Run a command as an event action, and read the atoms once no fiber can run *)
  let step session run observe =
    inside session (fun () ->
        let (_ : unit -> unit) = Uuu.spawn run in
        Uuu.settle ();
        observe ())
end

module type Spec = sig
  type cmd
  type state
  type env

  val show_cmd : cmd -> string
  val show_state : state -> string
  val arb_cmd : state -> cmd QCheck.arbitrary
  val init_state : state
  val next_state : cmd -> state -> state
  val precond : cmd -> state -> bool
  val init_env : unit -> env
  val handler : env -> (unit -> unit) -> unit
  val run : env -> cmd -> unit
  val observe : env -> state
end

module Make (S : Spec) = struct
  type _ STM.ty += State : S.state STM.ty

  (* Set by agree_test; the stores of the test run in fibers under it *)
  let switch = ref None

  module Model = struct
    type cmd = S.cmd
    type state = S.state
    type sut = { env : S.env; session : Session.t }

    let show_cmd = S.show_cmd
    let arb_cmd = S.arb_cmd
    let init_state = S.init_state
    let next_state = S.next_state
    let precond = S.precond

    let init_sut () =
      let env = S.init_env () in
      { env; session = Session.open_ ~sw:(Option.get !switch) (S.handler env) }

    let cleanup sut = Session.close sut.session

    let run cmd sut =
      STM.Res
        ( (State, S.show_state),
          Session.step sut.session (fun () -> S.run sut.env cmd) (fun () -> S.observe sut.env) )

    let postcond cmd state (res : STM.res) =
      match res with
      | STM.Res ((State, _), observed) -> observed = S.next_state cmd state
      | _ -> false
  end

  module Test = STM_sequential.Make (Model)

  let agree_test ~sw ~count ~name =
    switch := Some sw;
    Test.agree_test ~count ~name
end

module type Step_spec = sig
  type state
  type cmd
  type job
  type reply
  type view

  val state : unit -> state
  val init : state * job list
  val step : state -> cmd -> state * job list
  val answer : job -> reply -> cmd
  val arb_cmd : state -> cmd QCheck.arbitrary
  val arb_reply : reply QCheck.arbitrary
  val precond : cmd -> state -> bool
  val handler : (job -> reply) -> (unit -> unit) -> unit
  val run : cmd list -> unit
  val view : unit -> view
  val expected_view : state -> view
  val show_state : state -> string
  val show_cmd : cmd -> string
  val show_job : job -> string
  val show_view : view -> string
end

module Make_step (S : Step_spec) = struct
  (* The user's commands given on one screen (one, or the same twice, a double click before it is drawn again), or a
     reply *)
  type cmd = User of S.cmd list | Reply of S.reply

  (* What the test reads: the state, the jobs waiting for a reply (oldest first), and the view *)
  type observed = { state : S.state; waiting : S.job list; view : S.view }

  (* The model: the specification's state, and the jobs being done. Each command the user gives runs its jobs one after
     another, as Uuu.step_atom does: a chain is the job waiting for its reply, and the jobs still to do after it (the
     jobs of the commands its reply leads to come first). Chains wait in the order they started waiting *)
  type model = { spec : S.state; chains : (S.job * S.job list list) list }
  type _ STM.ty += Observed : observed STM.ty

  let show_observed { state; waiting; view } =
    Printf.sprintf "{ state = %s; waiting = [%s]; view = %s }" (S.show_state state)
      (String.concat "; " (List.map S.show_job waiting))
      (S.show_view view)

  let rec next = function
    | [] -> None
    | [] :: rest -> next rest
    | (job :: jobs) :: rest -> Some (job, jobs :: rest)

  let continue chains stack =
    match next stack with None -> chains | Some chain -> chains @ [ chain ]

  let next_state cmd model =
    match cmd with
    | User cmds ->
        List.fold_left
          (fun model cmd ->
            let spec, jobs = S.step model.spec cmd in
            { spec; chains = continue model.chains [ jobs ] })
          model cmds
    | Reply reply -> (
        match model.chains with
        | [] -> model
        | (job, rest) :: chains ->
            let spec, jobs = S.step model.spec (S.answer job reply) in
            { spec; chains = continue chains (jobs :: rest) })

  let expected model =
    { state = model.spec; waiting = List.map fst model.chains; view = S.expected_view model.spec }

  (* Set by agree_test; the stores of the test run in fibers under it *)
  let switch = ref None

  module Model = struct
    type nonrec cmd = cmd
    type state = model

    (* The jobs waiting for a reply, oldest first, with how to answer each *)
    type sut = { waiting : (S.job * S.reply Eio.Promise.u) Queue.t; session : Session.t }

    let show_cmd = function
      | User cmds -> "User [" ^ String.concat "; " (List.map S.show_cmd cmds) ^ "]"
      | Reply reply ->
          "Reply (" ^ (match S.arb_reply.print with Some print -> print reply | None -> "_") ^ ")"

    let arb_cmd model =
      let user = S.arb_cmd model.spec in
      QCheck.make ~print:show_cmd
        QCheck.Gen.(
          oneof
            [
              map (fun cmd -> User [ cmd ]) user.gen;
              map (fun reply -> Reply reply) S.arb_reply.gen;
              (* The same button twice on the same screen, a double click before it is drawn again. Not two different
                 buttons: whether the second is disabled is decided by the screen drawn before the first, which step
                 does not know *)
              map (fun cmd -> User [ cmd; cmd ]) user.gen;
            ])

    let init_state = { spec = fst S.init; chains = continue [] [ snd S.init ] }
    let next_state = next_state

    (* The button must be on the screen before the commands *)
    let precond cmd model =
      match cmd with
      | User cmds -> List.for_all (fun cmd -> S.precond cmd model.spec) cmds
      | Reply _ -> true

    let init_sut () =
      let waiting = Queue.create () in
      let reply job =
        let reply, resolver = Eio.Promise.create () in
        Queue.push (job, resolver) waiting;
        Eio.Promise.await reply
      in
      let session = Session.open_ ~sw:(Option.get !switch) (S.handler reply) in
      (* Read the atom once, which starts the init jobs, so they wait for a reply before the first command *)
      Session.inside session (fun () ->
          ignore (S.state ());
          Uuu.settle ());
      { waiting; session }

    let cleanup sut = Session.close sut.session

    let run cmd sut =
      STM.Res
        ( (Observed, show_observed),
          Session.step sut.session
            (fun () ->
              match cmd with
              | User cmds -> S.run cmds
              | Reply reply -> (
                  match Queue.take_opt sut.waiting with
                  | Some (_, resolver) -> Eio.Promise.resolve resolver reply
                  | None -> ()))
            (fun () ->
              {
                state = S.state ();
                waiting = List.of_seq (Seq.map fst (Queue.to_seq sut.waiting));
                view = S.view ();
              }) )

    let postcond cmd model (res : STM.res) =
      match res with
      | STM.Res ((Observed, _), observed) -> observed = expected (next_state cmd model)
      | _ -> false
  end

  module Test = STM_sequential.Make (Model)

  let agree_test ~sw ~count ~name =
    switch := Some sw;
    Test.agree_test ~count ~name
end
