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

    (* with_store stops the fibers started inside it when f returns, but qcheck-stm runs each command on its own.
       So each sequence keeps one with_store open in its own fiber, and sends it the commands to run inside *)
    type sut = {
      env : S.env;
      requests : (unit -> unit) option Eio.Stream.t;
      closed : unit Eio.Promise.t;
    }

    let show_cmd = S.show_cmd
    let arb_cmd = S.arb_cmd
    let init_state = S.init_state
    let next_state = S.next_state
    let precond = S.precond

    let init_sut () =
      let env = S.init_env () in
      let requests = Eio.Stream.create 0 in
      let closed, close = Eio.Promise.create () in
      Eio.Fiber.fork ~sw:(Option.get !switch) (fun () ->
          Fun.protect ~finally:(fun () -> Eio.Promise.resolve close ()) @@ fun () ->
          Uuu.with_store ~handler:(S.handler env) (Uuu.create_store ()) (fun () ->
              let rec serve () =
                match Eio.Stream.take requests with
                | None -> ()
                | Some request ->
                    request ();
                    serve ()
              in
              serve ()));
      { env; requests; closed }

    (* Run f inside the store of the sequence *)
    let inside sut f =
      let result, resolver = Eio.Promise.create () in
      Eio.Stream.add sut.requests
        (Some
           (fun () ->
             Eio.Promise.resolve resolver
               (match f () with value -> Ok value | exception e -> Error e)));
      match Eio.Promise.await result with Ok value -> value | Error e -> raise e

    let cleanup sut =
      Eio.Stream.add sut.requests None;
      Eio.Promise.await sut.closed

    let run cmd sut =
      STM.Res
        ( (State, S.show_state),
          inside sut (fun () ->
              let (_ : unit -> unit) = Uuu.spawn (fun () -> S.run sut.env cmd) in
              Uuu.settle ();
              S.observe sut.env) )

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
