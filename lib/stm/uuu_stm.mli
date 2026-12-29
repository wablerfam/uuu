(** qcheck-stm tests of atoms.

    The model is a pure state and a pure [next_state] (written by hand, or extracted from Rocq). The
    real atoms run in a store of their own for each generated sequence of commands
    ({!Uuu.with_store}), with a fake API as the handler. Each command runs the way an event handler
    does ({!Uuu.spawn}), then the test waits until no fiber can run ({!Uuu.settle}) and checks that
    what [observe] reads from the atoms equals the model's next state. A failure is shrunk to a
    short sequence of commands.

    {[
    module Shop_test = struct
      type cmd = Add of item | Checkout | Reply of string
      type state = ...
      type env = string Uuu_stm.Answers.t

      let init_env = Uuu_stm.Answers.create
      let handler answers f = match f () with () -> () | effect Charge _, k -> Effect.Deep.continue k (Uuu_stm.Answers.wait answers)
      let run answers = function Add item -> ... | Checkout -> Uuu.set_atom checkout_atom () | Reply r -> Uuu_stm.Answers.answer answers r
      let observe _ = Uuu.get_atom shop_atom (* the atoms read as a state of the model *)
      ...
    end

    module Test = Uuu_stm.Make (Shop_test)

    let () =
      Eio_brr.start @@ fun () ->
      Eio.Switch.run @@ fun sw ->
      exit (QCheck_base_runner.run_tests [ Test.agree_test ~sw ~count:500 ~name:"shop" ])
    ]} *)

(** A fake API answered step by step: a fetch in the handler waits with {!wait}, and a command
    answers it with {!answer} *)
module Answers : sig
  type 'a t

  val create : unit -> 'a t

  val wait : 'a t -> 'a
  (** [wait answers] waits until it is answered (call it in a clause of the handler) *)

  val answer : 'a t -> 'a -> unit
  (** [answer answers value] answers the oldest {!wait} with [value]; does nothing if none waits *)

  val waiting : 'a t -> int
  (** How many {!wait} are not answered yet *)
end

module type Spec = sig
  type cmd
  (** What the user and the outside world do *)

  type state
  (** The model. Compared with [=] *)

  type env
  (** What one sequence of commands shares with the handler, such as {!Answers} *)

  val show_cmd : cmd -> string
  val show_state : state -> string
  val arb_cmd : state -> cmd QCheck.arbitrary
  val init_state : state
  val next_state : cmd -> state -> state

  val precond : cmd -> state -> bool
  (** Whether the command may be generated in this state *)

  val init_env : unit -> env

  val handler : env -> (unit -> unit) -> unit
  (** The handler of the store, as in {!Uuu.run} (a fake API) *)

  val run : env -> cmd -> unit
  (** Runs the command in the store, as an event handler does. It may wait (a write that waits for a
      fetch, say); the test does not wait for it to finish, only until it waits *)

  val observe : env -> state
  (** Reads the atoms as a state of the model. When an atom holds the model's state itself (a
      specification extracted from Rocq, say), it is just {!Uuu.get_atom} *)
end

module Make (S : Spec) : sig
  val agree_test : sw:Eio.Switch.t -> count:int -> name:string -> QCheck.Test.t
  (** A test that runs [count] generated sequences of commands, each in a store run in a fiber under
      [sw] *)
end
