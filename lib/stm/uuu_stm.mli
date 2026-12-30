(** qcheck-stm tests of atoms.

    The model is a pure state and a pure [next_state] (written by hand, or extracted from Rocq). The
    real atoms run in a store of their own for each generated sequence of commands
    ({!Uuu.with_store}), with a fake API as the handler. Each command runs the way an event handler
    does ({!Uuu.spawn}), then the test waits until no fiber can run ({!Uuu.settle}) and checks that
    what [observe] reads from the atoms equals the model's next state. A failure is shrunk to a
    short sequence of commands.

    A hand-written model of a hypothetical shop whose [checkout_atom] charges the cart:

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

(** {1 Atoms stepped by a specification}

    For a {!Uuu.step_atom} the model needs no hand-written [next_state]: it is the specification's
    [step] itself, with the jobs being done. Each user command and each reply to a job is stepped
    with [step]; the jobs it returns are done one after another, as {!Uuu.step_atom} does them.
    After every command, the test checks the state of the atom, the jobs waiting for a reply (so a
    job done twice, or not at all, or with other contents, fails), and what the view shows. The user
    sometimes gives the same command twice on the same screen (a double click), which checks that
    the second press is refused by [step] when the first one should have made it useless.

    {[
    module Shop_test = struct
      type state = Shop.state
      type cmd = Shop.cmd
      type job = Shop.job
      type reply = Approve of string | Decline of string
      type view = (string * bool) list (* each button's label, and whether it is disabled *)

      let state () = Uuu.get_atom Shop.shop_atom
      let init = (Spec.init, [])
      let step = Spec.step
      let answer _ = function Approve receipt -> Spec.Paid receipt | Decline m -> Declined (Shop.Card_declined m)
      let handler reply f =
        match f () with
        | () -> ()
        | effect Shop.Charge items, k -> (
            match reply (Spec.Charge items) with
            | Approve receipt -> Effect.Deep.continue k receipt
            | Decline m -> Effect.Deep.discontinue k (Shop.Payment_declined m))
      let run cmds = (* Uuu.render_tree once, then Uuu.fire the button of each cmd *)
      let view () = (* read the buttons of Uuu.render_tree Shop_view.view *)
      let expected_view state = (* what the specification says they should be *)
      (* arb_cmd, arb_reply, precond, show_state, show_cmd, show_job, show_view *)
    end

    module Test = Uuu_stm.Make_step (Shop_test)
    ]}

    This is [examples/05_verified/test/main.ml], shortened *)

module type Step_spec = sig
  type state
  (** The specification's state. Compared with [=] *)

  type cmd
  (** The specification's commands *)

  type job
  (** The jobs the specification's [step] returns. Compared with [=] *)

  type reply
  (** What the fake API answers a job with *)

  type view
  (** What the test reads from the view. Compared with [=] *)

  val state : unit -> state
  (** Reads the state of the atom under test, made with {!Uuu.step_atom}. It only reads, so a read
      atom of it will do when the step atom itself is hidden *)

  val init : state * job list
  (** The first state and the jobs to do first, as passed to {!Uuu.step_atom}. The test reads the
      atom once before the first command, which starts the jobs *)

  val step : state -> cmd -> state * job list
  (** The specification's [step] (the one the atom runs) *)

  val answer : job -> reply -> cmd
  (** The command the atom's [perform] should make of [job] when the fake API answers [reply]. This
      is what is checked about [perform] *)

  val arb_cmd : state -> cmd QCheck.arbitrary
  (** The commands the user gives (not the ones that are replies to jobs) *)

  val arb_reply : reply QCheck.arbitrary

  val precond : cmd -> state -> bool
  (** Whether the user can give the command in this state (for example, there is a button for it).
      For a double click it is checked against the state before it, the screen it is pressed on *)

  val handler : (job -> reply) -> (unit -> unit) -> unit
  (** The fake API: a handler, as in {!Uuu.run}, that answers each effect a job performs with
      [reply job], which waits until a command answers it. Call [reply] exactly once for each job:
      the test pairs each reply with the oldest job still waiting *)

  val run : cmd list -> unit
  (** Gives the commands as the user would, one after another on the same screen: render it once
      with {!Uuu.render_tree}, then press the button of each command on that tree with {!Uuu.fire}.
      The test gives one command, or the same one twice (a double click before the screen is drawn
      again: the button is pressed again as it was drawn, even if the first press disabled it), so a
      second press that the specification should refuse, such as paying twice, is tested. For the
      model to hold, a button disabled on the screen must be one whose command [step] refuses *)

  val view : unit -> view
  (** Reads the view, for example with {!Uuu.render_tree} *)

  val expected_view : state -> view
  (** What the view should show in a state, from the specification's functions *)

  val show_state : state -> string
  val show_cmd : cmd -> string
  val show_job : job -> string
  val show_view : view -> string
end

module Make_step (S : Step_spec) : sig
  val agree_test : sw:Eio.Switch.t -> count:int -> name:string -> QCheck.Test.t
  (** A test that runs [count] generated sequences of user commands and replies, each in a store run
      in a fiber under [sw] *)
end
