(* Atoms and stores (shaped like Jotai). See uuu.mli for the public surface *)
open Brr

(* A type with no values. Used as the argument of a read atom's write, so set cannot be called *)
type nothing = |

(* Something subscribed to an atom. Read atoms have refresh: when a value changes they are recomputed in dependency order if stale (key is that atom's id,
   dependents are the subscribers of that atom). Those without refresh (draws, Uuu.sub_atom) are told through run after recomputing ends *)
type subscriber = {
  run : unit -> unit;
  refresh : (unit -> unit) option;
  key : int;
  dependents : unit -> subscriber list;
}

(* One subscription. Unsubscribing only sets active to false; inactive ones are dropped from the list in one pass once they are more than half
   (scanning the list on every unsubscribe costs quadratic time per recompute when many atoms read one atom) *)
type subscription = { subscriber : subscriber; mutable active : bool }

(* The state of one atom in a store. value is a promise of the result (a value, or the exception the computation raised), None if not computed yet.
   version grows each time the value changes. subscriptions holds the subscriptions (newest first, inactive ones mixed in); total is their count and live the active count. With at least one, the atom is mounted (as in Jotai).
   start is called before reading (for a read atom, it computes if not computed yet or if a dependency changed).
   mount and unmount add and remove a read atom's subscriptions to its dependencies. stop_on_mount stops the on_mount action.
   abandon drops in-flight computations and subscriptions when with_store ends (the next use starts fresh) *)
type ('value, 'arg) state = {
  mutable value : ('value, exn) result Eio.Promise.t option;
  mutable version : int;
  mutable subscriptions : subscription list;
  mutable total : int;
  mutable live : int;
  mutable mounted : bool;
  start : unit -> unit;
  mount : unit -> unit;
  unmount : unit -> unit;
  mutable stop_on_mount : unit -> unit;
  abandon : unit -> unit;
}

(* A Hashtbl keyed by atom id (the generic Hashtbl calls the polymorphic hash and compare on every lookup) *)
module Ids = Hashtbl.Make (struct
  type t = int

  let equal = Int.equal

  (* Ids are small non-negative ints; Int.hash goes through the generic hash, which is slow under js_of_ocaml *)
  let hash id = id
end)

(* Active subscriptions *)
let subscribers_of state =
  List.filter_map
    (fun subscription -> if subscription.active then Some subscription.subscriber else None)
    state.subscriptions

(* Where atom states live (Jotai's store). states maps atom ids to states.
   context is set by run and with_store: the function that installs the app's handler, and the switch. waits maps a read atom's id to the ids of the atoms its computation is reading now (to detect cycles) *)
type store = {
  states : Obj.t Ids.t;
  mutable context : (((unit -> unit) -> unit) * Eio.Switch.t) option;
  waits : int list Ids.t;
}

(* An atom holds only its definition; the store holds its state (as in Jotai). make creates the state in a store; write is the write called by set, and set returns its result (the return value of Jotai's write).
   on_mount is an action that runs only while mounted (Uuu.on_mount_atom). id is used to look up the state in a store and to avoid subscribing to the same atom twice.
   cached_store and cached_state are the store looked up last and the atom's state in it (an app has one store, so a read rarely looks
   up the table; a store never drops a state, so the cache stays right) *)
type ('value, 'arg, 'result) atom = {
  id : int;
  make : store -> ('value, 'arg) state;
  write : store -> 'arg -> 'result;
  mutable on_mount : (unit -> unit) option;
  mutable cached_store : Obj.t;
  mutable cached_state : Obj.t;
}

(* Give each atom its own id *)
let next_id = Stdlib.ref 0

let new_id () =
  incr next_id;
  !next_id

let create_store () = { states = Ids.create 64; context = None; waits = Ids.create 16 }

(* The store used when none is given (Jotai's getDefaultStore) *)
let default_store = create_store ()

(* The store of the current fiber (a fiber-local value). Set by run and with_store, and inherited by fibers forked from there *)
let current_store : store Eio.Fiber.key = Eio.Fiber.create_key ()

let current () =
  match Eio.Fiber.get current_store with
  | Some store -> store
  | None | (exception Effect.Unhandled _) -> default_store

(* The state of an atom in a store, created if missing (the same atom always has the same state type, so storing it through Obj is safe) *)
let state_of : type v a r. store -> (v, a, r) atom -> (v, a) state =
 fun store atom ->
  if atom.cached_store == Obj.repr store then Obj.obj atom.cached_state
  else
    let state =
      match Ids.find_opt store.states atom.id with
      | Some state -> Obj.obj state
      | None ->
          let state = atom.make store in
          Ids.replace store.states atom.id (Obj.repr state);
          state
    in
    atom.cached_store <- Obj.repr store;
    atom.cached_state <- Obj.repr state;
    state

(* Functions returning the subscribers of atoms whose value changed. Changes made while notifying are added here and notified later *)
let changed : (unit -> subscriber list) list Stdlib.ref = Stdlib.ref []
let propagating = Stdlib.ref false

(* Announce that a value changed. Sort the dependent read atoms in dependency (topological) order and recompute each stale one once, then
   notify draws and Uuu.sub_atom (as in Jotai: even with diamond dependencies, new and old values are never mixed in one computation) *)
let announce state =
  state.version <- state.version + 1;
  changed := (fun () -> subscribers_of state) :: !changed;
  if not !propagating then (
    propagating := true;
    Fun.protect ~finally:(fun () -> propagating := false) @@ fun () ->
    while !changed <> [] do
      let batch = List.rev !changed in
      changed := [];
      (* Pushing in post-order puts dependents later *)
      let visited = Ids.create 16 in
      let order = Stdlib.ref [] in
      let rec visit subscriber =
        if Option.is_some subscriber.refresh && not (Ids.mem visited subscriber.key) then (
          Ids.replace visited subscriber.key ();
          List.iter visit (subscriber.dependents ());
          order := subscriber :: !order)
      in
      List.iter (fun subscribers -> List.iter visit (subscribers ())) batch;
      (* Atoms whose value changed on recompute are added to changed, and draws and Uuu.sub_atom are notified in the next round *)
      List.iter
        (fun subscriber -> Option.iter (fun refresh -> refresh ()) subscriber.refresh)
        !order;
      List.iter
        (fun subscribers ->
          List.iter
            (fun subscriber -> if Option.is_none subscriber.refresh then subscriber.run ())
            (subscribers ()))
        batch
    done)

(* Store the value and announce it *)
let notify state value =
  state.value <- Some value;
  announce state

(* Read an atom's value. For a read atom, this starts the computation. Wait if it is computing; raise its exception if it failed *)
let value_of store atom =
  let state = state_of store atom in
  state.start ();
  match state.value with
  | Some promise -> (
      let result =
        match Eio.Promise.peek promise with
        | Some result -> result
        | None -> Eio.Promise.await promise
      in
      match result with Ok value -> value | Error e -> raise e)
  | None -> failwith "Uuu.get_atom on an atom that has no value yet"

(* Tell the reading place (a read atom computation, an event handler, a view function) which atom was read *)
type _ Effect.t += Get : ('value, 'arg, 'result) atom -> 'value Effect.t

let get_atom atom = Effect.perform (Get atom)

(* Read an atom without waiting: its promise (used by unwrap). Like Get, it becomes a dependency *)
type _ Effect.t +=
  | Peek : ('value, 'arg, 'result) atom -> ('value, exn) result Eio.Promise.t Effect.t

(* The text of an exception for the console. Failure and Invalid_argument messages are printed unescaped, and unhandled effects by name
   (Printexc printers apply to the whole app, so they are not overridden) *)
let message_of = function
  | Failure message -> "Failure: " ^ message
  | Invalid_argument message -> "Invalid_argument: " ^ message
  | Effect.Unhandled (Get _) ->
      "Unhandled: Uuu.get_atom (called outside a read atom computation, an event handler or a view \
       function)"
  | Effect.Unhandled e -> "Unhandled: " ^ Obj.Extension_constructor.(name (of_val e))
  | e -> Printexc.to_string e

(* Whether we are inside a view function or a read atom computation (a fiber-local value). set there is an error, since redraws or recomputes would never end *)
let reading : unit Eio.Fiber.key = Eio.Fiber.create_key ()

(* One transition. add changes, per store, the count of its unfinished parts (f, and regions waiting to redraw) (used for the pending of Uuu.transition).
   types are the types added with add_transition_type (React's addTransitionType; passed to the view transition) *)
type transition = { add : store -> int -> unit; types : string list Stdlib.ref }

(* Whether we are inside start_transition (a fiber-local value). Redraws from set inside it keep the previous content while waiting (React's startTransition) *)
let current_transition : transition Eio.Fiber.key = Eio.Fiber.create_key ()

let start_transition f =
  Eio.Fiber.with_binding current_transition { add = (fun _ _ -> ()); types = Stdlib.ref [] } f

(* Add a type to the current transition. Does nothing outside a transition (React's addTransitionType) *)
let add_transition_type name =
  match Eio.Fiber.get current_transition with
  | Some { types; _ } -> if not (List.mem name !types) then types := !types @ [ name ]
  | None | (exception Effect.Unhandled _) -> ()

let set_atom atom arg =
  (match Eio.Fiber.get reading with
  | Some () ->
      invalid_arg
        "Uuu.set_atom called inside a view function or a read atom (call it from an event handler, \
         write or on_mount)"
  | None | (exception Effect.Unhandled _) -> ());
  atom.write (current ()) arg

(* The exception used to stop an action *)
exception Stopped

(* Run an action (an event handler or on_mount) in its own fiber in the store, and return a function that stops it. Installs the app's handler; get inside reads without subscribing.
   get is handled outside the handler, so it also works inside handler clauses. An exception is only printed to the console and stops nothing else *)
let spawn store action =
  match store.context with
  | None -> fun () -> ()
  | Some (handler, sw) ->
      (* Whether it was stopped, or has finished. Not stopped after finishing (the cancellation context is no longer usable) *)
      let stopped = Stdlib.ref false in
      let finished = Stdlib.ref false in
      let cancel_action = Stdlib.ref (fun () -> ()) in
      Eio.Fiber.fork ~sw (fun () ->
          Eio.Fiber.with_binding current_store store @@ fun () ->
          (* Allow set even when forked by a mount during a draw *)
          Eio.Fiber.without_binding reading @@ fun () ->
          (* Even when forked by a mount inside a transition, set inside is not a transition *)
          Eio.Fiber.without_binding current_transition @@ fun () ->
          try
            Eio.Cancel.sub @@ fun cancel ->
            (cancel_action := fun () -> Eio.Cancel.cancel cancel Stopped);
            Fun.protect ~finally:(fun () -> finished := true) @@ fun () ->
            match handler action with
            | () -> ()
            | effect Get read, k -> (
                match value_of store read with
                | value -> Effect.Deep.continue k value
                | exception e -> Effect.Deep.discontinue k e)
          with
          | _ when !stopped -> ()
          (* Re-raise only when the whole app is stopping. Anything else (including a leaked Cancelled) is only printed to the console *)
          | e when Eio.Switch.get_error sw = None ->
              let reason =
                match e with
                | Effect.Unhandled _ ->
                    "performed an effect with no handler (check the ~handler of Uuu.run)"
                | _ -> "exception in action"
              in
              Console.error [ Jstr.v (reason ^ ": " ^ message_of e) ]);
      fun () ->
        if not !finished then (
          stopped := true;
          !cancel_action ())

(* Subscribe in the store and return a function that unsubscribes. The first subscription mounts (before adding, so notifications from mount do not arrive).
   When the last subscription is removed, unmount after the current work yields (so a redraw that unsubscribes and resubscribes right away does not unmount) *)
let subscribe store atom subscriber =
  let state = state_of store atom in
  if not state.mounted then (
    state.mounted <- true;
    state.mount ();
    Option.iter (fun on_mount -> state.stop_on_mount <- spawn store on_mount) atom.on_mount);
  (* A new value per subscription (if the same subscriber resubscribes and then removes the old subscription, the new one stays) *)
  let subscription = { subscriber; active = true } in
  state.subscriptions <- subscription :: state.subscriptions;
  state.total <- state.total + 1;
  state.live <- state.live + 1;
  fun () ->
    if subscription.active then (
      subscription.active <- false;
      state.live <- state.live - 1;
      if state.total > 2 * state.live then (
        state.subscriptions <- List.filter (fun other -> other.active) state.subscriptions;
        state.total <- state.live));
    match store.context with
    | Some (_, sw) when state.live = 0 ->
        Eio.Fiber.fork ~sw (fun () ->
            Eio.Fiber.yield ();
            if state.live = 0 && state.mounted then (
              state.mounted <- false;
              state.stop_on_mount ();
              state.unmount ()))
    | _ -> ()

(* A subscription that only notifies (draws, Uuu.sub_atom) *)
let listener run = { run; refresh = None; key = 0; dependents = (fun () -> []) }

(* Subscribe in the current store (Jotai's store.sub) *)
let sub_atom atom f = subscribe (current ()) atom (listener f)

(* Attach an action that runs only while mounted (Jotai's onMount). It is stopped on unmount, so write cleanup with Fun.protect or similar *)
let on_mount_atom atom f = atom.on_mount <- Some f

(* Comparison like JS Object.is (used by Jotai and React). Strings and floats, which JS compares by value, are compared by content; everything else with == *)
let same a b =
  a == b
  ||
  let a = Obj.repr a and b = Obj.repr b in
  Obj.is_block a && Obj.is_block b
  && Obj.tag a = Obj.tag b
  && (Obj.tag a = Obj.string_tag || Obj.tag a = Obj.double_tag)
  && compare a b = 0

(* React memo's default comparison (shallowEqual). same, or for records, tuples and variants, the same shape with every field same *)
let shallow_equal a b =
  same a b
  ||
  let a = Obj.repr a and b = Obj.repr b in
  Obj.is_block a && Obj.is_block b
  && Obj.tag a = Obj.tag b
  && Obj.tag a < Obj.lazy_tag
  && Obj.size a = Obj.size b
  &&
  let rec fields i = i >= Obj.size a || (same (Obj.field a i) (Obj.field b i) && fields (i + 1)) in
  fields 0

(* What set takes for an atom with a value (Jotai's SetStateAction). A value, or a function from the current value to the next *)
type 'a set_state_action = [ `Value of 'a | `Update of 'a -> 'a ]

(* The start of a state that is never computed (atoms with a value, write atoms) *)
let no_start () = ()

(* A state that only holds a value (atoms with a value, write atoms) *)
let value_state value =
  let rec state =
    {
      value = Some (Eio.Promise.create_resolved (Ok value));
      version = 0;
      subscriptions = [];
      total = 0;
      live = 0;
      mounted = false;
      start = no_start;
      mount = (fun () -> ());
      unmount = (fun () -> ());
      stop_on_mount = (fun () -> ());
      abandon =
        (fun () ->
          (* Leftover unsubscribe functions called later must not decrement live *)
          List.iter (fun subscription -> subscription.active <- false) state.subscriptions;
          state.subscriptions <- [];
          state.total <- 0;
          state.live <- 0;
          state.mounted <- false;
          state.stop_on_mount <- (fun () -> ()));
    }
  in
  state

(* An atom with a value. set replaces the value. An equal value (same, Jotai's Object.is) is not announced *)
let atom value =
  let rec atom =
    {
      id = new_id ();
      make = (fun _ -> value_state value);
      write =
        (fun store (action : _ set_state_action) ->
          let state = state_of store atom in
          (* An atom with a value always has a value *)
          let old =
            match Option.bind state.value Eio.Promise.peek with Some (Ok old) -> old | _ -> value
          in
          let value = match action with `Value value -> value | `Update f -> f old in
          if not (same old value) then notify state (Eio.Promise.create_resolved (Ok value)));
      on_mount = None;
      cached_store = Obj.repr ();
      cached_state = Obj.repr ();
    }
  in
  atom

(* A write atom. Its value is () *)
let write_atom write =
  {
    id = new_id ();
    make = (fun _ -> value_state ());
    write = (fun _ arg -> write arg);
    on_mount = None;
    cached_store = Obj.repr ();
    cached_state = Obj.repr ();
  }

(* An atom a computation read. changed tells whether it changed since (a read atom is refreshed first); subscribe_dep subscribes to it *)
type dep = { changed : unit -> bool; subscribe_dep : subscriber -> unit -> unit }

(* The exception that stops the previous computation on recompute *)
exception Recomputed

(* Whether the computation of from waits on target, following the atoms being read. Cycle-closing edges are never added, so the walk ends *)
let rec reaches waits (from : int) target =
  from = target
  || List.exists
       (fun next -> reaches waits next target)
       (Option.value ~default:[] (Ids.find_opt waits from))

(* A read-write atom. read is computed when the atom is read. While mounted, each change to an atom read with get inside stops the previous computation and recomputes.
   On unmount, the subscriptions to dependencies are removed; an in-flight computation goes on (as in Jotai). If read while unmounted, it recomputes only if a dependency changed.
   read may perform effects *)
let read_write_atom read write =
  let id = new_id () in
  (* Per-store state. In-flight computations are also per store *)
  let make store =
    (* The function that stops the current computation, whether it is computing, the unresolved promise, the atoms the previous computation read, and the functions that remove dependency subscriptions while mounted.
       held are the previous computation's subscriptions, kept until the new computation finishes (an atom read after an await is not unmounted during the await, as in Jotai) *)
    let stop = Stdlib.ref (fun () -> ()) in
    let computing = Stdlib.ref false in
    let pending = Stdlib.ref None in
    let deps = Stdlib.ref [] in
    let unsubscribes = Stdlib.ref [] in
    let held = Stdlib.ref [] in
    let release unsubscribes = List.iter (fun unsubscribe -> unsubscribe ()) unsubscribes in
    let unsubscribe_all () =
      release (!unsubscribes @ !held);
      unsubscribes := [];
      held := []
    in
    let rec state =
      {
        value = None;
        version = 0;
        subscriptions = [];
        total = 0;
        live = 0;
        mounted = false;
        start = (fun () -> if (not state.mounted) && stale () then compute ());
        mount =
          (fun () ->
            unsubscribes := List.map (fun dep -> dep.subscribe_dep subscriber) !deps;
            if stale () then compute ());
        (* A computation in progress goes on, and its value is kept for the next read (as Jotai does not abort a pending
           promise on unmount; it is stopped only when it is computed again) *)
        unmount = (fun () -> unsubscribe_all ());
        stop_on_mount = (fun () -> ());
        abandon =
          (fun () ->
            unsubscribe_all ();
            !stop ();
            (stop := fun () -> ());
            computing := false;
            pending := None;
            (* Drop an unfinished value (the next read recomputes) *)
            (match state.value with
            | Some promise when Option.is_none (Eio.Promise.peek promise) -> state.value <- None
            | _ -> ());
            (* Leftover unsubscribe functions called later must not decrement live *)
            List.iter (fun subscription -> subscription.active <- false) state.subscriptions;
            state.subscriptions <- [];
            state.total <- 0;
            state.live <- 0;
            state.mounted <- false;
            state.stop_on_mount <- (fun () -> ()));
      }
    (* What is passed when subscribing to dependencies. When a value changes, the notifier calls refresh in dependency order *)
    and subscriber =
      {
        run = (fun () -> ());
        refresh = Some (fun () -> if state.mounted && stale () then compute ());
        key = id;
        dependents = (fun () -> subscribers_of state);
      }
    (* Not computed yet, or an atom it read changed *)
    and stale () = Option.is_none state.value || List.exists (fun dep -> dep.changed ()) !deps
    and compute () =
      !stop ();
      (* Keep the previous computation's subscriptions until the new computation finishes *)
      held := !unsubscribes @ !held;
      unsubscribes := [];
      deps := [];
      match store.context with
      | None -> failwith "read an atom outside Uuu.run or Uuu.with_store"
      | Some (wrap, sw) ->
          (* The previous value. Compared when the computation finishes; an equal value (same) is not announced *)
          let previous = Option.bind state.value Eio.Promise.peek in
          (* If the previous computation is still unresolved, feed the new result into its promise (so waiters are not stranded) *)
          let promise, resolver =
            match !pending with
            | Some pair -> pair
            | None ->
                let pair = Eio.Promise.create () in
                pending := Some pair;
                pair
          in
          state.value <- Some promise;
          (* Whether it was announced as computing *)
          let announced = Stdlib.ref false in
          (* Whether it was stopped, or the computation has finished. Not stopped after finishing (the cancellation context is no longer usable) *)
          let stopped = Stdlib.ref false in
          let finished = Stdlib.ref false in
          (* Store the result. A stopped computation stores nothing (after being stopped it keeps running until it reaches a wait).
             If it was not announced as computing, announce only when the value changed *)
          let finish result =
            if not !stopped then (
              (* The atoms read by the new computation are already subscribed, so remove the previous computation's subscriptions *)
              release !held;
              held := [];
              pending := None;
              Eio.Promise.resolve resolver result;
              let same =
                match (previous, result) with
                | Some (Ok old), Ok value -> same old value
                | _ -> false
              in
              if (not !announced) && not same then announce state)
          in
          Eio.Fiber.fork ~sw (fun () ->
              Eio.Fiber.with_binding current_store store @@ fun () ->
              (* Remember each atom read, and subscribe if mounted. Reading one twice counts once. The read ids are kept
                 in a list while there are few (most computations read a few atoms), and in a Hashtbl beyond that *)
              let tracked = Stdlib.ref [] in
              let tracked_count = Stdlib.ref 0 in
              let tracked_table = Stdlib.ref None in
              let seen id =
                match !tracked_table with
                | Some table -> Ids.mem table id
                | None -> List.exists (Int.equal id) !tracked
              in
              let remember id =
                match !tracked_table with
                | Some table -> Ids.replace table id ()
                | None ->
                    tracked := id :: !tracked;
                    incr tracked_count;
                    if !tracked_count > 8 then (
                      let table = Ids.create 32 in
                      List.iter (fun id -> Ids.replace table id ()) !tracked;
                      tracked_table := Some table)
              in
              let track : type v a r. (v, a, r) atom -> unit =
               fun read ->
                if (not !stopped) && not (seen read.id) then (
                  remember read.id;
                  let read_state = state_of store read in
                  let version = read_state.version in
                  let dep =
                    {
                      changed =
                        (fun () ->
                          read_state.start ();
                          read_state.version <> version);
                      subscribe_dep = (fun subscriber -> subscribe store read subscriber);
                    }
                  in
                  deps := dep :: !deps;
                  if state.mounted then
                    unsubscribes := dep.subscribe_dep subscriber :: !unsubscribes)
              in
              try
                Eio.Cancel.sub @@ fun cancel ->
                (stop :=
                   fun () ->
                     if not !finished then (
                       stopped := true;
                       Eio.Cancel.cancel cancel Recomputed));
                computing := true;
                Fun.protect ~finally:(fun () ->
                    finished := true;
                    if not !stopped then computing := false)
                @@ fun () ->
                (* get is handled outside the app's handler, so it also works inside handler clauses, and becomes a dependency too *)
                match
                  Eio.Fiber.with_binding reading () @@ fun () ->
                  let result = Stdlib.ref None in
                  wrap (fun () -> result := Some (read ()));
                  !result
                with
                | Some value -> finish (Ok value)
                | None ->
                    finish
                      (Error (Failure "the handler of Uuu.run did not call the atom computation"))
                (* Waiting runs in handler clauses, so exceptions go back to the get site with discontinue *)
                | effect Get read, k -> (
                    let read_state = state_of store read in
                    match Option.bind read_state.value Eio.Promise.peek with
                    (* Already computed, and reading it computes nothing (a value, or a mounted read atom, which is kept
                       up to date): no wait, so no cycle to look for *)
                    | Some result when read_state.mounted || read_state.start == no_start -> (
                        track read;
                        match result with
                        | Ok value -> Effect.Deep.continue k value
                        | Error e -> Effect.Deep.discontinue k e)
                    | _ -> (
                        if
                          (* If the atom being read waits on this atom (through the atoms it reads), both would wait forever, so fail *)
                          reaches store.waits read.id id
                        then Effect.Deep.discontinue k (Failure "atoms read each other in a cycle")
                        else
                          let reads = Option.value ~default:[] (Ids.find_opt store.waits id) in
                          Ids.replace store.waits id (read.id :: reads);
                          match
                            Fun.protect
                              ~finally:(fun () ->
                                let reads =
                                  Option.value ~default:[] (Ids.find_opt store.waits id)
                                in
                                (* A stopped computation and the new one may read the same atom, so remove only one *)
                                let rec remove_one = function
                                  | [] -> []
                                  | other :: rest ->
                                      if other = read.id then rest else other :: remove_one rest
                                in
                                match remove_one reads with
                                | [] -> Ids.remove store.waits id
                                | reads -> Ids.replace store.waits id reads)
                              (fun () ->
                                (state_of store read).start ();
                                track read;
                                value_of store read)
                          with
                          | value -> Effect.Deep.continue k value
                          | exception e -> Effect.Deep.discontinue k e))
                | effect Peek read, k -> (
                    let read_state = state_of store read in
                    read_state.start ();
                    track read;
                    match read_state.value with
                    | Some promise -> Effect.Deep.continue k promise
                    | None ->
                        Effect.Deep.discontinue k (Failure "read an atom that has no value yet"))
                | exception (Eio.Cancel.Cancelled _ as e) -> raise e
                (* On failure, put the atom in the failed state (suspense shows its error) *)
                | exception e -> finish (Error e)
              with
              | _ when !stopped -> ()
              | e when Eio.Switch.get_error sw = None ->
                  Console.error [ Jstr.v ("exception in atom computation: " ^ message_of e) ]);
          (* If it did not finish without stopping (for example it waits on a fetch), announce it as computing (draws show the fallback) *)
          if Option.is_none (Eio.Promise.peek promise) && not !announced then (
            announced := true;
            announce state)
    in
    state
  in
  {
    id;
    make;
    write = (fun _ arg -> write arg);
    on_mount = None;
    cached_store = Obj.repr ();
    cached_state = Obj.repr ();
  }

(* A read atom. The write argument is nothing, so set cannot be called *)
let read_atom read = read_write_atom read (function (_ : nothing) -> . : nothing -> unit)

(* The same atom always gets the same unwrapped atom (Jotai memoizes it too) *)
let unwraps = Ids.create 16

(* A ref of its own in each store (an atom whose state is a fresh ref) *)
let store_ref init =
  {
    id = new_id ();
    make = (fun _ -> value_state (Stdlib.ref init));
    write = (fun _ () -> ());
    on_mount = None;
    cached_store = Obj.repr ();
    cached_state = Obj.repr ();
  }

(* Jotai's unwrap. An atom that peeks at target: None while it is computing, then Some value, and its failure is raised
   where it is read. While target computes, a fiber waits for the result (value_of) and bumps tick, which recomputes it.
   Unmounting does not stop the target's computation (as in Jotai), so the wait is not stranded. last is the promise already waited on in the store, so recomputing while loading does not start another wait. Writing
   it writes target *)
let unwrap : type v a r. (v, a, r) atom -> (v option, a, r) atom =
 fun target ->
  match Ids.find_opt unwraps target.id with
  | Some unwrapped -> Obj.obj unwrapped
  | None ->
      let tick = atom 0 in
      let last_ref = store_ref None in
      let unwrapped =
        read_write_atom
          (fun () ->
            ignore (get_atom tick);
            let promise = Effect.perform (Peek target) in
            match Eio.Promise.peek promise with
            | Some (Ok value) -> Some value
            | Some (Error e) -> raise e
            | None ->
                let store = current () in
                let last = value_of store last_ref in
                (match !last with
                | Some waited when waited == promise -> ()
                | _ ->
                    last := Some promise;
                    let (_ : unit -> unit) =
                      spawn store (fun () ->
                          (try ignore (value_of store target) with
                          | Eio.Cancel.Cancelled _ as e -> raise e
                          | _ -> ());
                          tick.write store (`Update succ))
                    in
                    ());
                None)
          (fun arg -> set_atom target arg)
      in
      Ids.replace unwraps target.id (Obj.repr unwrapped);
      unwrapped

(* Jotai's atomFamily. One atom per param, kept until removed. Params are compared structurally (Hashtbl) *)
let atom_family make =
  let atoms = Hashtbl.create 8 in
  let get param =
    match Hashtbl.find_opt atoms param with
    | Some atom -> atom
    | None ->
        let atom = make param in
        Hashtbl.replace atoms param atom;
        atom
  in
  (get, Hashtbl.remove atoms)

(* An atom stepped by a step function (one extracted from a Rocq specification). Writing a command steps the state with no wait
   in between (so two clicks never both see the old state), then runs each job it returned in order with perform, and steps
   the command perform made of it the same way (its jobs run before the next job). The state changes only through step *)
let step_atom ~init:(init, init_jobs) ~step ~perform =
  let state_atom = atom init in
  let rec send cmd =
    let state, jobs = step (get_atom state_atom) cmd in
    set_atom state_atom (`Value state);
    run jobs
  and run jobs = List.iter (fun job -> send (perform job)) jobs in
  (* The init jobs start the first time the atom is read in a running store, as a read atom starts fetching, in a fiber of
     their own like an event handler's action (so unmounting does not stop them). first holds, per store, the init jobs
     not performed yet and whether they are running. If with_store ends while they run, the job being performed and the
     ones after it start again on the next read (it never returned a command, so the state did not step for it). If
     perform raises, the rest are dropped, as in set_atom *)
  let first = store_ref (init_jobs, false) in
  (* Bumped when the init jobs are stopped, so the next read computes again and starts them *)
  let stopped = atom 0 in
  read_write_atom
    (fun () ->
      ignore (get_atom stopped);
      let first = get_atom first in
      let store = current () in
      (match !first with
      | _ :: _, false when store.context <> None ->
          let rec go () =
            match fst !first with
            | [] -> ()
            | job :: jobs ->
                let cmd = perform job in
                first := (jobs, true);
                send cmd;
                go ()
          in
          first := (fst !first, true);
          ignore
            (spawn store (fun () ->
                 match go () with
                 | () -> first := ([], false)
                 | exception (Eio.Cancel.Cancelled _ as e) ->
                     first := (fst !first, false);
                     stopped.write store (`Update succ);
                     raise e
                 | exception e ->
                     first := ([], false);
                     raise e)
              : unit -> unit)
      | _ -> ());
      get_atom state_atom)
    send

(* A read atom of the value read returns, waiting (the nearest suspense shows its fallback) while it is None. While it
   waits it subscribes to the query (query_atom), so a change wakes it even when nothing has mounted it (a read in an
   event handler, Uuu.render_tree outside a suspense); while mounted, the change recomputes it first, which stops the wait *)
let option_atom read =
  let query_atom = read_atom read in
  read_atom (fun () ->
      let rec value () =
        match get_atom query_atom with
        | Some value -> value
        | None ->
            let changed, resolver = Eio.Promise.create () in
            let unsubscribe =
              sub_atom query_atom (fun () ->
                  if not (Eio.Promise.is_resolved changed) then Eio.Promise.resolve resolver ())
            in
            Fun.protect ~finally:unsubscribe (fun () -> Eio.Promise.await changed);
            value ()
      in
      value ())

(* React's useTransition. pending_atom is true until f passed to start finishes and the regions redrawn by set inside f are drawn (also while f waits, as in React's async transitions).
   Setting it true is an update outside the transition, so it is drawn right away *)
let transition () =
  let count_atom = atom 0 in
  let pending_atom = read_atom (fun () -> get_atom count_atom > 0) in
  let add store n = count_atom.write store (`Update (fun count -> count + n)) in
  let start f =
    let store = current () in
    add store 1;
    Fun.protect ~finally:(fun () -> add store (-1)) @@ fun () ->
    Eio.Fiber.with_binding current_transition { add; types = Stdlib.ref [] } f
  in
  (pending_atom, start)

(* Run f in the store. Inside f, get_atom, set_atom and sub_atom read and write, and read atoms are computed (for tests and work without a screen).
   When f ends, fibers forked inside it (on_mount and others) are stopped, and in-flight computations and subscriptions are dropped (the store can be used again) *)
let with_store ?(handler = fun f -> f ()) store f =
  let result = Stdlib.ref None in
  (* Clean up even when f raises (a failed test), so the store can be used again *)
  ( Fun.protect ~finally:(fun () ->
        store.context <- None;
        (* State types differ per atom, but only abandon is called, so any type will do *)
        Ids.iter (fun _ state -> (Obj.obj state : (unit, unit) state).abandon ()) store.states;
        Ids.reset store.waits)
  @@ fun () ->
    try
      Eio.Switch.run @@ fun sw ->
      store.context <- Some (handler, sw);
      ( Eio.Fiber.with_binding current_store store @@ fun () ->
        match handler (fun () -> result := Some (f ())) with
        | () -> ()
        | effect Get read, k -> (
            match value_of store read with
            | value -> Effect.Deep.continue k value
            | exception e -> Effect.Deep.discontinue k e) );
      Eio.Switch.fail sw Stopped
    with Stopped -> () );
  match !result with
  | Some value -> value
  | None -> failwith "the handler of Uuu.with_store did not call f"
