(* Atom tests. Each runs in a new store, so they do not affect each other *)

(* Number of failed tests *)
let failures = Stdlib.ref 0

let check name ok =
  if not ok then incr failures;
  print_endline ((if ok then "ok   " else "FAIL ") ^ name)

let sleep ms = Eio_brr.G.set_timeout ~ms

(* Run f in a new store *)
let test ?handler f = Uuu.with_store ?handler (Uuu.create_store ()) f

(* If f raises, return the exception *)
let error_of f = match f () with _ -> None | exception e -> Some e

let primitive () =
  let count_atom = Uuu.atom 0 in
  test (fun () ->
      let notified = Stdlib.ref 0 in
      let (_ : unit -> unit) = Uuu.sub_atom count_atom (fun () -> incr notified) in
      Uuu.set_atom count_atom (`Value 1);
      Uuu.set_atom count_atom (`Value 1);
      check "atom with a value: reads the value that was set" (Uuu.get_atom count_atom = 1);
      check "atom with a value: setting the same value does not notify" (!notified = 1));
  let list_atom = Uuu.atom [ 1 ] in
  test (fun () ->
      let notified = Stdlib.ref 0 in
      let (_ : unit -> unit) = Uuu.sub_atom list_atom (fun () -> incr notified) in
      Uuu.set_atom list_atom (`Value [ 1 ]);
      check
        "atom with a value: a different list with the same content notifies (like Jotai's \
         Object.is)"
        (!notified = 1));
  let name_atom = Uuu.atom "a" in
  test (fun () ->
      let notified = Stdlib.ref 0 in
      let (_ : unit -> unit) = Uuu.sub_atom name_atom (fun () -> incr notified) in
      Uuu.set_atom name_atom (`Value (String.make 1 'a'));
      check
        "atom with a value: a string with the same content does not notify (like Jotai's Object.is)"
        (!notified = 0))

let derived () =
  let count_atom = Uuu.atom 1 in
  let computes = Stdlib.ref 0 in
  let parity_atom =
    Uuu.read_atom (fun () ->
        incr computes;
        Uuu.get_atom count_atom mod 2)
  in
  test (fun () ->
      let notified = Stdlib.ref 0 in
      let unsubscribe = Uuu.sub_atom parity_atom (fun () -> incr notified) in
      check "read atom: reads the computed value" (Uuu.get_atom parity_atom = 1);
      Uuu.set_atom count_atom (`Value 3);
      check "read atom: does not notify if the result is the same" (!notified = 0);
      Uuu.set_atom count_atom (`Value 4);
      check "read atom: notifies when the result changes"
        (!notified = 1 && Uuu.get_atom parity_atom = 0);
      unsubscribe ();
      Eio.Fiber.yield ();
      let before = !computes in
      ignore (Uuu.get_atom parity_atom);
      check "read atom: while unmounted, does not recompute if dependencies did not change"
        (!computes = before);
      Uuu.set_atom count_atom (`Value 5);
      check "read atom: while unmounted, recomputes on read if a dependency changed"
        (Uuu.get_atom parity_atom = 1 && !computes = before + 1))

let async () =
  let count_atom = Uuu.atom 1 in
  let finished = Stdlib.ref [] in
  let slow_atom =
    Uuu.read_atom (fun () ->
        let count = Uuu.get_atom count_atom in
        sleep 30;
        finished := count :: !finished;
        count * 10)
  in
  test (fun () ->
      let (_ : unit -> unit) = Uuu.sub_atom slow_atom (fun () -> ()) in
      sleep 10;
      Uuu.set_atom count_atom (`Value 2);
      check "async atom: a waiting get receives the recomputed result" (Uuu.get_atom slow_atom = 20);
      check "async atom: a dependency change stops the previous computation" (!finished = [ 2 ]))

let mount () =
  let count_atom = Uuu.atom 0 in
  let events = Stdlib.ref [] in
  Uuu.on_mount_atom count_atom (fun () ->
      events := "mount" :: !events;
      Fun.protect ~finally:(fun () -> events := "unmount" :: !events) @@ fun () -> sleep 1000);
  test (fun () ->
      let first = Uuu.sub_atom count_atom (fun () -> ()) in
      let second = Uuu.sub_atom count_atom (fun () -> ()) in
      check "on_mount: runs on the first subscription" (!events = [ "mount" ]);
      first ();
      Eio.Fiber.yield ();
      Eio.Fiber.yield ();
      check "on_mount: not stopped while a subscription remains" (!events = [ "mount" ]);
      second ();
      Eio.Fiber.yield ();
      Eio.Fiber.yield ();
      check "on_mount: stopped when the last subscription is removed"
        (!events = [ "unmount"; "mount" ]))

let cycle () =
  let self_ref = Stdlib.ref (Uuu.read_atom (fun () -> 0)) in
  let self_atom = Uuu.read_atom (fun () -> Uuu.get_atom !self_ref + 1) in
  self_ref := self_atom;
  let b_ref = Stdlib.ref (Uuu.read_atom (fun () -> 0)) in
  let a_atom =
    Uuu.read_atom (fun () ->
        sleep 10;
        Uuu.get_atom !b_ref + 1)
  in
  let b_atom = Uuu.read_atom (fun () -> Uuu.get_atom a_atom + 1) in
  b_ref := b_atom;
  test (fun () ->
      let is_cycle = function Some (Failure _) -> true | _ -> false in
      check "cycle: reading itself is a Failure"
        (is_cycle (error_of (fun () -> Uuu.get_atom self_atom)));
      check "cycle: reading each other after a wait is a Failure"
        (is_cycle (error_of (fun () -> Uuu.get_atom b_atom))))

let set_in_read () =
  let count_atom = Uuu.atom 0 in
  let bad_atom = Uuu.read_atom (fun () -> Uuu.set_atom count_atom (`Value 1)) in
  test (fun () ->
      check "set inside a read atom is Invalid_argument"
        (match error_of (fun () -> Uuu.get_atom bad_atom) with
        | Some (Invalid_argument _) -> true
        | _ -> false))

let stores () =
  let count_atom = Uuu.atom 0 in
  let double_atom = Uuu.read_atom (fun () -> Uuu.get_atom count_atom * 2) in
  let first = Uuu.create_store () in
  let second = Uuu.create_store () in
  Uuu.with_store first (fun () -> Uuu.set_atom count_atom (`Value 5));
  check "store: another store's value does not change"
    (Uuu.with_store second (fun () -> Uuu.get_atom double_atom) = 0
    && Uuu.with_store first (fun () -> Uuu.get_atom double_atom) = 10)

(* An app effect. Tests can swap the handler *)
type _ Effect.t += Find_name : int -> string Effect.t

let handler () =
  let name_atom = Uuu.read_atom (fun () -> Effect.perform (Find_name 1)) in
  let with_fake_name f =
    match f () with
    | () -> ()
    | effect Find_name id, k -> Effect.Deep.continue k (Printf.sprintf "name%d" id)
  in
  test ~handler:with_fake_name (fun () ->
      check "handler: the handler receives the effect of a read atom"
        (Uuu.get_atom name_atom = "name1"))

(* An effect that waits. A handler that returns cancellation (Cancelled) to the perform site with discontinue can be stopped by a recompute *)
type _ Effect.t += Slow_double : int -> int Effect.t

let handler_wait () =
  let finished = Stdlib.ref [] in
  let with_slow f =
    match f () with
    | () -> ()
    | effect Slow_double n, k -> (
        match
          sleep 30;
          finished := n :: !finished;
          n * 2
        with
        | doubled -> Effect.Deep.continue k doubled
        | exception e -> Effect.Deep.discontinue k e)
  in
  let count_atom = Uuu.atom 1 in
  let double_atom =
    Uuu.read_atom (fun () -> Effect.perform (Slow_double (Uuu.get_atom count_atom)))
  in
  test ~handler:with_slow (fun () ->
      let (_ : unit -> unit) = Uuu.sub_atom double_atom (fun () -> ()) in
      sleep 10;
      Uuu.set_atom count_atom (`Value 2);
      check "handler: a recompute while waiting in a clause still receives the new result"
        (Uuu.get_atom double_atom = 4);
      check "handler: the previous computation waiting in a clause is stopped" (!finished = [ 2 ]));
  (* Unmounted while waiting in a clause, the computation goes on (as in Jotai), and the next read uses its value *)
  test ~handler:with_slow (fun () ->
      finished := [];
      let unsubscribe = Uuu.sub_atom double_atom (fun () -> ()) in
      sleep 10;
      unsubscribe ();
      sleep 50;
      let before = !finished in
      let value = Uuu.get_atom double_atom in
      check
        "handler: unmounted while waiting in a clause, the computation goes on and the next read \
         does not recompute"
        (before = [ 1 ] && value = 2 && !finished = [ 1 ]))

(* While recomputing, atoms read by the previous computation are not unmounted (including atoms read after a wait) *)
let no_flapping () =
  let count_atom = Uuu.atom 1 in
  let later_atom = Uuu.atom 0 in
  let mounts = Stdlib.ref 0 in
  Uuu.on_mount_atom later_atom (fun () -> incr mounts);
  let slow_atom =
    Uuu.read_atom (fun () ->
        let count = Uuu.get_atom count_atom in
        sleep 20;
        count + Uuu.get_atom later_atom)
  in
  test (fun () ->
      let (_ : unit -> unit) = Uuu.sub_atom slow_atom (fun () -> ()) in
      ignore (Uuu.get_atom slow_atom);
      Uuu.set_atom count_atom (`Value 2);
      check "recompute: an atom read after a wait is not unmounted during the wait"
        (Uuu.get_atom slow_atom = 2 && !mounts = 1))

(* set returns the return value of write. set waits until the write finishes *)
let write_result () =
  let count_atom = Uuu.atom 1 in
  let save_atom =
    Uuu.write_atom (fun n ->
        sleep 10;
        Uuu.set_atom count_atom (`Update (fun count -> count + n));
        if n > 0 then Ok (Uuu.get_atom count_atom) else Error "cannot add 0 or less")
  in
  test (fun () ->
      check "write result: set returns the result of the finished write"
        (Uuu.set_atom save_atom 2 = Ok 3 && Uuu.get_atom count_atom = 3);
      check "write result: can return a failure"
        (Uuu.set_atom save_atom 0 = Error "cannot add 0 or less");
      Uuu.set_atom count_atom (`Update (fun count -> count * 10));
      check "set (`Update f): replaces from the current value" (Uuu.get_atom count_atom = 30))

(* Diamond dependency. Even if c reads b first, changing a computes c once, with the new a and the new b *)
let diamond () =
  let a_atom = Uuu.atom 1 in
  let b_atom = Uuu.read_atom (fun () -> Uuu.get_atom a_atom * 10) in
  let seen = Stdlib.ref [] in
  let c_atom =
    Uuu.read_atom (fun () ->
        let b = Uuu.get_atom b_atom in
        let a = Uuu.get_atom a_atom in
        seen := (a, b) :: !seen;
        a + b)
  in
  test (fun () ->
      let notified = Stdlib.ref 0 in
      let (_ : unit -> unit) = Uuu.sub_atom c_atom (fun () -> incr notified) in
      ignore (Uuu.get_atom c_atom);
      seen := [];
      Uuu.set_atom a_atom (`Value 2);
      check "diamond: computes once with only new values, and notifies once"
        (!seen = [ (2, 20) ] && !notified = 1 && Uuu.get_atom c_atom = 22))

type _ Effect.t += Ask : int Effect.t

(* An atom read with get inside a handler clause can be read, and becomes a dependency too *)
let get_in_handler () =
  let base_atom = Uuu.atom 1 in
  let asked_atom = Uuu.read_atom (fun () -> Effect.perform Ask * 2) in
  let with_base f =
    match f () with
    | () -> ()
    | effect Ask, k -> (
        match Uuu.get_atom base_atom with
        | base -> Effect.Deep.continue k base
        | exception e -> Effect.Deep.discontinue k e)
  in
  test ~handler:with_base (fun () ->
      let (_ : unit -> unit) = Uuu.sub_atom asked_atom (fun () -> ()) in
      let first = Uuu.get_atom asked_atom in
      Uuu.set_atom base_atom (`Value 5);
      check "handler: an atom read with get inside a clause becomes a dependency"
        (first = 2 && Uuu.get_atom asked_atom = 10))

(* When a handler returns a failure with discontinue, it becomes an exception at the perform site (as in Algebraic Effects and Handlers).
   The model's try can catch it, and Fun.protect's finally runs on failure and also when stopped while waiting *)
type _ Effect.t += Fetch_number : int Effect.t

let handler_failure () =
  let with_failing f =
    match f () with
    | () -> ()
    | effect Fetch_number, k -> (
        match failwith "api" with
        | number -> Effect.Deep.continue k number
        | exception e -> Effect.Deep.discontinue k e)
  in
  let cleaned = Stdlib.ref false in
  let caught_atom =
    Uuu.read_atom (fun () ->
        match
          Fun.protect ~finally:(fun () -> cleaned := true) (fun () -> Effect.perform Fetch_number)
        with
        | number -> number
        | exception Failure _ -> -1)
  in
  test ~handler:with_failing (fun () ->
      check "handler: a failure returned with discontinue can be caught by try at the perform site"
        (Uuu.get_atom caught_atom = -1);
      check "handler: a failure returned with discontinue runs the model's finally" !cleaned);
  let uncaught_atom = Uuu.read_atom (fun () -> Effect.perform Fetch_number + 1) in
  test ~handler:with_failing (fun () ->
      check "handler: if not caught at the perform site, it becomes the atom's failure"
        (error_of (fun () -> Uuu.get_atom uncaught_atom) = Some (Failure "api")));
  let with_slow f =
    match f () with
    | () -> ()
    | effect Fetch_number, k -> (
        match
          sleep 30;
          10
        with
        | number -> Effect.Deep.continue k number
        | exception e -> Effect.Deep.discontinue k e)
  in
  let count_atom = Uuu.atom 0 in
  let cleanups = Stdlib.ref 0 in
  let sum_atom =
    Uuu.read_atom (fun () ->
        let count = Uuu.get_atom count_atom in
        Fun.protect
          ~finally:(fun () -> incr cleanups)
          (fun () -> count + Effect.perform Fetch_number))
  in
  test ~handler:with_slow (fun () ->
      let (_ : unit -> unit) = Uuu.sub_atom sum_atom (fun () -> ()) in
      sleep 10;
      Uuu.set_atom count_atom (`Value 1);
      check "handler: stopped while waiting, the stopped computation's finally runs"
        (Uuu.get_atom sum_atom = 11 && !cleanups = 2))

(* The pending of Uuu.transition is true until f passed to start finishes (also while f waits, like React's useTransition) *)
let transition_pending () =
  let pending_atom, start = Uuu.transition () in
  let tab_atom = Uuu.atom 0 in
  test (fun () ->
      let seen = Stdlib.ref [] in
      let (_ : unit -> unit) =
        Uuu.sub_atom pending_atom (fun () -> seen := Uuu.get_atom pending_atom :: !seen)
      in
      let before = Uuu.get_atom pending_atom in
      let inside = Stdlib.ref false in
      start (fun () ->
          Uuu.set_atom tab_atom (`Value 1);
          sleep 10;
          inside := Uuu.get_atom pending_atom);
      check "transition: pending is false before start" (not before);
      check "transition: pending is true while f waits" !inside;
      check "transition: pending returns to false when f finishes"
        ((not (Uuu.get_atom pending_atom)) && List.rev !seen = [ true; false ]))

(* An atom that another atom's computation is waiting on is not stopped when its subscriptions are gone *)
let transitive_wait () =
  let slow_atom =
    Uuu.read_atom (fun () ->
        sleep 20;
        7)
  in
  let outer_atom = Uuu.read_atom (fun () -> Uuu.get_atom slow_atom + 1) in
  let trigger_atom = Uuu.atom () in
  let result = Stdlib.ref None in
  Uuu.on_mount_atom trigger_atom (fun () -> result := Some (Uuu.get_atom outer_atom));
  test (fun () ->
      let unsubscribe = Uuu.sub_atom slow_atom (fun () -> ()) in
      let (_ : unit -> unit) = Uuu.sub_atom trigger_atom (fun () -> ()) in
      unsubscribe ();
      sleep 50;
      check "unmount: an atom another computation waits on is not stopped" (!result = Some 8))

(* When with_store ends, in-flight computations and subscriptions are dropped, and the same store can be used again *)
let reuse () =
  let count_atom = Uuu.atom 1 in
  let slow_atom =
    Uuu.read_atom (fun () ->
        let count = Uuu.get_atom count_atom in
        sleep 20;
        count * 10)
  in
  let store = Uuu.create_store () in
  Uuu.with_store store (fun () ->
      let (_ : unit -> unit) = Uuu.sub_atom slow_atom (fun () -> ()) in
      ());
  check "with_store: a finished store can be used again"
    (Uuu.with_store store (fun () ->
         let notified = Stdlib.ref 0 in
         let (_ : unit -> unit) = Uuu.sub_atom slow_atom (fun () -> incr notified) in
         let first = Uuu.get_atom slow_atom in
         Uuu.set_atom count_atom (`Value 2);
         first = 10 && Uuu.get_atom slow_atom = 20 && !notified > 0))

(* spawn runs an action the way a click does, and settle waits until no fiber can run, without timing (Ask is the effect defined above) *)

let testing () =
  let status_atom = Uuu.atom `Idle in
  let (answer : int Eio.Promise.t), resolver = Eio.Promise.create () in
  let fetch_atom = Uuu.read_atom (fun () -> Effect.perform Ask) in
  let run_atom =
    Uuu.write_atom (fun () ->
        Uuu.set_atom status_atom (`Value `Running);
        let value = Uuu.get_atom fetch_atom in
        Uuu.set_atom status_atom (`Value (`Done value)))
  in
  let handler f =
    match f () with () -> () | effect Ask, k -> Effect.Deep.continue k (Eio.Promise.await answer)
  in
  test ~handler (fun () ->
      let (_ : unit -> unit) = Uuu.spawn (fun () -> Uuu.set_atom run_atom ()) in
      Uuu.settle ();
      check "settle: an action runs until it waits on a promise"
        (Uuu.get_atom status_atom = `Running);
      Eio.Promise.resolve resolver 7;
      Uuu.settle ();
      check "settle: once answered, the computation and the action finish"
        (Uuu.get_atom status_atom = `Done 7));
  let asked = Stdlib.ref 0 in
  let handler f =
    match f () with
    | () -> ()
    | effect Ask, k ->
        incr asked;
        Effect.Deep.continue k 1
  in
  test ~handler (fun () ->
      let (_ : unit -> unit) = Uuu.spawn (fun () -> ignore (Effect.perform Ask)) in
      Uuu.settle ();
      check "spawn: the handler of with_store is installed in the action" (!asked = 1));
  let done_atom = Uuu.atom false in
  test (fun () ->
      let (_ : unit -> unit) =
        Uuu.spawn (fun () ->
            sleep 20;
            Uuu.set_atom done_atom (`Value true))
      in
      Uuu.settle ();
      check "settle: does not wait for a timer" (not (Uuu.get_atom done_atom));
      sleep 40;
      check "spawn: the action keeps running after settle" (Uuu.get_atom done_atom));
  let count_atom = Uuu.atom 0 in
  test (fun () ->
      let stop =
        Uuu.spawn (fun () ->
            sleep 20;
            Uuu.set_atom count_atom (`Value 1))
      in
      stop ();
      sleep 40;
      check "spawn: the returned function stops the action" (Uuu.get_atom count_atom = 0))

let unwraps () =
  let answer = Stdlib.ref None in
  let count_atom = Uuu.atom 1 in
  let slow_atom =
    Uuu.read_atom (fun () ->
        let count = Uuu.get_atom count_atom in
        let promise, resolver = Eio.Promise.create () in
        answer := Some resolver;
        if count < 0 then failwith "negative";
        Eio.Promise.await promise * count)
  in
  let answer value = Option.iter (fun resolver -> Eio.Promise.resolve resolver value) !answer in
  test (fun () ->
      let unwrapped = Uuu.unwrap slow_atom in
      check "unwrap: the same atom gives the same unwrapped atom" (Uuu.unwrap slow_atom == unwrapped);
      let notified = Stdlib.ref 0 in
      let (_ : unit -> unit) = Uuu.sub_atom unwrapped (fun () -> incr notified) in
      check "unwrap: None while computing, without waiting" (Uuu.get_atom unwrapped = None);
      answer 10;
      Uuu.settle ();
      check "unwrap: Some once computed, and notifies"
        (Uuu.get_atom unwrapped = Some 10 && !notified > 0);
      Uuu.set_atom count_atom (`Value 2);
      Uuu.settle ();
      check "unwrap: None again when the atom recomputes" (Uuu.get_atom unwrapped = None);
      answer 10;
      Uuu.settle ();
      check "unwrap: then the new value" (Uuu.get_atom unwrapped = Some 20);
      Uuu.set_atom count_atom (`Value (-1));
      Uuu.settle ();
      check "unwrap: reading raises when the computation raises"
        (match Uuu.get_atom unwrapped with exception Failure _ -> true | _ -> false));
  test (fun () ->
      Uuu.set_atom count_atom (`Value 3);
      let unwrapped = Uuu.unwrap slow_atom in
      check "unwrap: unmounted, None" (Uuu.get_atom unwrapped = None);
      answer 1;
      Uuu.settle ();
      check "unwrap: unmounted, the value once computed" (Uuu.get_atom unwrapped = Some 3));
  let total_atom = Uuu.atom 0 in
  let add_atom =
    Uuu.read_write_atom
      (fun () -> Uuu.get_atom total_atom)
      (fun n ->
        Uuu.set_atom total_atom (`Update (( + ) n));
        Uuu.get_atom total_atom)
  in
  test (fun () ->
      check "unwrap: writing writes the atom and returns its result"
        (Uuu.set_atom (Uuu.unwrap add_atom) 5 = 5 && Uuu.get_atom total_atom = 5))

let trees () =
  let answer = Stdlib.ref None in
  let slow_atom =
    Uuu.read_atom (fun () ->
        let promise, resolver = Eio.Promise.create () in
        answer := Some resolver;
        Eio.Promise.await promise)
  in
  let failing_atom = Uuu.read_atom (fun () -> failwith "broken") in
  let name_atom = Uuu.atom "a" in
  let view () =
    let open Uuu in
    El.div
      ~at:[ At.class' "x"; At.class' "y"; At.id "root" ]
      [
        El.txt (get_atom name_atom);
        El.key "k"
          (El.suspense ~fallback:(El.txt "loading")
             ~error:(fun _ -> El.txt "error")
             (fun () -> El.splice [ El.txtf "%d" (get_atom slow_atom) ]));
        El.suspense ~fallback:(El.txt "loading")
          ~error:(function Failure message -> El.txt message | _ -> El.txt "?")
          (fun () -> El.memo (fun () -> El.txt (get_atom failing_atom)) ());
      ]
  in
  let open Uuu in
  test (fun () ->
      let root children =
        [
          Tree_element
            {
              tag = "div";
              key = None;
              at = [ ("class", "x y"); ("id", "root") ];
              on = [];
              children;
            };
        ]
      in
      check
        "render_tree: a suspense whose content waits shows the fallback, one that raises shows \
         error"
        (render_tree view
        = root
            [
              Tree_text "a";
              Tree_suspense { shows = `Fallback; children = [ Tree_text "loading" ] };
              Tree_suspense { shows = `Error (Failure "broken"); children = [ Tree_text "broken" ] };
            ]);
      Option.iter (fun resolver -> Eio.Promise.resolve resolver 7) !answer;
      Uuu.settle ();
      set_atom name_atom (`Value "b");
      check "render_tree: once computed, the content, with the current values"
        (render_tree view
        = root
            [
              Tree_text "b";
              Tree_suspense { shows = `Content; children = [ Tree_text "7" ] };
              Tree_suspense { shows = `Error (Failure "broken"); children = [ Tree_text "broken" ] };
            ]))

let events () =
  let items_atom = Uuu.atom [ "a"; "b" ] in
  let clicked_atom = Uuu.atom [] in
  let prevented = Stdlib.ref false in
  let view () =
    let open Uuu in
    El.ul
      (List.map
         (fun item ->
           El.key item
             (El.li
                [
                  El.button
                    ~at:
                      [
                        At.on Brr.Ev.click (fun ev ->
                            Brr.Ev.prevent_default ev;
                            prevented := true;
                            fun () ->
                              set_atom clicked_atom (`Update (fun items -> items @ [ item ])));
                      ]
                    [ El.txt item ];
                ]))
         (get_atom items_atom))
  in
  let open Uuu in
  test (fun () ->
      let buttons () =
        match render_tree view with
        | [ Tree_element { children = items; _ } ] ->
            List.map
              (function
                | Tree_element { key; children = [ button ]; _ } -> (key, button)
                | _ -> failwith "not an item")
              items
        | _ -> failwith "not a list"
      in
      let items = buttons () in
      check "render_tree: an element has the key of El.key"
        (List.map fst items = [ Some "a"; Some "b" ]);
      check "render_tree: an element lists the events it listens to"
        (match List.assoc (Some "b") items with
        | Tree_element { on = [ "click" ]; _ } -> true
        | _ -> false);
      fire (List.assoc (Some "b") items) "click";
      Uuu.settle ();
      check "fire: calls the handler with an event, and runs the action it returns"
        (get_atom clicked_atom = [ "b" ] && !prevented);
      check "fire: an element that does not listen raises"
        (match fire (List.assoc (Some "a") items) "input" with
        | () -> false
        | exception Invalid_argument _ -> true);
      let disabled_atom = Uuu.atom 0 in
      (match
         render_tree (fun () ->
             El.button
               ~at:
                 [ At.disabled; At.on Brr.Ev.click (fun _ () -> set_atom disabled_atom (`Value 1)) ]
               [])
       with
      | [ button ] -> fire button "click"
      | _ -> ());
      Uuu.settle ();
      check "fire: a disabled button gets no event, as in the browser" (get_atom disabled_atom = 0))

let steps () =
  (* A counter. Fetch asks for two numbers ("a" and "b"); a reply of 0 asks again (its name with a prime) *)
  let step count = function
    | `Add n -> (count + n, [])
    | `Fetch -> (count, [ "a"; "b" ])
    | `Got (name, n) -> (count + n, if n = 0 then [ name ^ "'" ] else [])
  in
  let asked = Stdlib.ref [] in
  let answers = Stdlib.ref [ 0; 10; 100 ] in
  let perform name =
    let n = List.hd !answers in
    answers := List.tl !answers;
    asked := !asked @ [ name ];
    `Got (name, n)
  in
  let count_atom = Uuu.step_atom ~init:(0, []) ~step ~perform in
  test (fun () ->
      Uuu.set_atom count_atom (`Add 1);
      check "step_atom: reads the state stepped by the command" (Uuu.get_atom count_atom = 1);
      Uuu.set_atom count_atom `Fetch;
      check "step_atom: runs the jobs in order, and a reply's jobs before the next job"
        (!asked = [ "a"; "a'"; "b" ]);
      check "step_atom: steps each reply" (Uuu.get_atom count_atom = 111))

let first_steps () =
  (* The first jobs: each asks for its name's length *)
  let asked = Stdlib.ref [] in
  let perform name =
    asked := !asked @ [ name ];
    String.length name
  in
  let sum_atom =
    Uuu.step_atom ~init:(0, [ "a"; "bb" ]) ~step:(fun sum n -> (sum + n, [])) ~perform
  in
  Uuu.with_store (Uuu.create_store ()) (fun () ->
      check "step_atom: the first jobs do not start before the atom is read" (!asked = []);
      ignore (Uuu.get_atom sum_atom);
      Uuu.settle ();
      check "step_atom: the first read starts the first jobs" (!asked = [ "a"; "bb" ]);
      check "step_atom: the first jobs are stepped" (Uuu.get_atom sum_atom = 3);
      Uuu.settle ();
      check "step_atom: the first jobs run once in a store" (!asked = [ "a"; "bb" ]));
  test (fun () ->
      ignore (Uuu.get_atom sum_atom);
      Uuu.settle ();
      check "step_atom: another store runs its own first jobs" (Uuu.get_atom sum_atom = 3))

let options () =
  let value_atom = Uuu.atom None in
  let some_atom = Uuu.option_atom (fun () -> Uuu.get_atom value_atom) in
  test (fun () ->
      let unwrapped = Uuu.unwrap some_atom in
      let (_ : unit -> unit) = Uuu.sub_atom unwrapped ignore in
      check "option_atom: waits while None" (Uuu.get_atom unwrapped = None);
      Uuu.set_atom value_atom (`Value (Some 3));
      Uuu.settle ();
      check "option_atom: the value once Some" (Uuu.get_atom unwrapped = Some 3))

let options_unmounted () =
  let value_atom = Uuu.atom None in
  let some_atom = Uuu.option_atom (fun () -> Uuu.get_atom value_atom) in
  test (fun () ->
      let read = Stdlib.ref None in
      let (_ : unit -> unit) = Uuu.spawn (fun () -> read := Some (Uuu.get_atom some_atom)) in
      Uuu.settle ();
      Uuu.set_atom value_atom (`Value (Some 5));
      Uuu.settle ();
      check "option_atom: read where nothing mounts it, it still wakes up once Some" (!read = Some 5))

let unwrap_unmount () =
  let computes = Stdlib.ref 0 in
  let answer = Stdlib.ref None in
  let slow_atom =
    Uuu.read_atom (fun () ->
        incr computes;
        let promise, resolver = Eio.Promise.create () in
        answer := Some resolver;
        Eio.Promise.await promise)
  in
  test (fun () ->
      let unwrapped = Uuu.unwrap slow_atom in
      let unsubscribe = Uuu.sub_atom unwrapped ignore in
      ignore (Uuu.get_atom unwrapped);
      unsubscribe ();
      Uuu.settle ();
      Option.iter (fun resolver -> Eio.Promise.resolve resolver 4) !answer;
      Uuu.settle ();
      check "unwrap: unmounted while loading, the computation goes on and is not redone"
        (Uuu.get_atom unwrapped = Some 4 && !computes = 1))

(* Reusing a store in another with_store. A computation, the first jobs of a step atom and an unwrap left unfinished in
   the previous one are not stuck in the next one *)
let store_reuse () =
  let answer = Stdlib.ref None in
  let reply value = Option.iter (fun resolver -> Eio.Promise.resolve resolver value) !answer in
  let slow_atom =
    Uuu.read_atom (fun () ->
        let promise, resolver = Eio.Promise.create () in
        answer := Some resolver;
        Eio.Promise.await promise)
  in
  let store = Uuu.create_store () in
  (try
     Uuu.with_store store (fun () ->
         let (_ : unit -> unit) = Uuu.spawn (fun () -> ignore (Uuu.get_atom slow_atom)) in
         Uuu.settle ();
         failwith "a failed test")
   with Failure _ -> ());
  let result = Stdlib.ref None in
  Uuu.with_store store (fun () ->
      let (_ : unit -> unit) = Uuu.spawn (fun () -> result := Some (Uuu.get_atom slow_atom)) in
      Uuu.settle ();
      reply 5;
      Uuu.settle ());
  check
    "with_store: after f raised, the store can be used again (a computation left unfinished is \
     redone)"
    (!result = Some 5);
  let job_answer = Stdlib.ref None in
  let step_atom =
    Uuu.step_atom ~init:(0, [ () ])
      ~step:(fun state () -> (state + 1, []))
      ~perform:(fun () ->
        let promise, resolver = Eio.Promise.create () in
        job_answer := Some resolver;
        Eio.Promise.await promise)
  in
  let store = Uuu.create_store () in
  Uuu.with_store store (fun () ->
      ignore (Uuu.get_atom step_atom);
      Uuu.settle ());
  Uuu.with_store store (fun () ->
      ignore (Uuu.get_atom step_atom);
      Uuu.settle ();
      Option.iter (fun resolver -> Eio.Promise.resolve resolver ()) !job_answer;
      Uuu.settle ();
      check
        "step_atom: first jobs left unfinished by the previous with_store start again in the next \
         one"
        (Uuu.get_atom step_atom = 1));
  let unwrapped = Uuu.unwrap slow_atom in
  let store = Uuu.create_store () in
  Uuu.with_store store (fun () -> ignore (Uuu.get_atom unwrapped));
  Uuu.with_store store (fun () ->
      ignore (Uuu.get_atom unwrapped);
      Uuu.settle ();
      reply 6;
      Uuu.settle ();
      check "unwrap: left waiting by the previous with_store, it gets the value in the next one"
        (Uuu.get_atom unwrapped = Some 6));
  (* The atom finished, but the previous with_store ended before the wait saw it *)
  let unwrapped = Uuu.unwrap slow_atom in
  let store = Uuu.create_store () in
  Uuu.with_store store (fun () ->
      ignore (Uuu.get_atom unwrapped);
      Uuu.settle ();
      reply 7;
      Eio.Fiber.yield ());
  Uuu.with_store store (fun () ->
      Uuu.settle ();
      check
        "unwrap: when the atom finished as the previous with_store ended, the next one gets the \
         value"
        (Uuu.get_atom unwrapped = Some 7))

let fire_more () =
  let open Uuu in
  let log_atom = atom [] in
  let add name = set_atom log_atom (`Update (fun log -> log @ [ name ])) in
  test (fun () ->
      let first, inside, once =
        match
          render_tree (fun () ->
              El.div
                [
                  El.button
                    ~at:
                      [
                        At.on Brr.Ev.click (fun _ -> failwith "broken");
                        At.on Brr.Ev.click (fun _ () -> add "second");
                      ]
                    [];
                  El.button ~at:[ At.on ~once:true Brr.Ev.click (fun _ () -> add "once") ] [];
                  El.fieldset ~at:[ At.disabled ]
                    [ El.button ~at:[ At.on Brr.Ev.click (fun _ () -> add "inside") ] [] ];
                ])
        with
        | [ Tree_element { children = [ b1; b2; Tree_element { children = [ b3 ]; _ } ]; _ } ] ->
            (b1, b3, b2)
        | _ -> failwith "not the tree"
      in
      fire first "click";
      fire inside "click";
      fire once "click";
      fire once "click";
      Uuu.settle ();
      check "fire: a handler that raises does not stop the others"
        (List.mem "second" (get_atom log_atom));
      check "fire: a button in a disabled fieldset gets no event"
        (not (List.mem "inside" (get_atom log_atom)));
      check "fire: a once handler runs once"
        (List.length (List.filter (( = ) "once") (get_atom log_atom)) = 1))

let indexed () =
  let open Uuu in
  test (fun () ->
      match
        render_tree (fun () ->
            El.ul (El.indexed (fun i x -> El.li [ El.txtf "%d %s" i x ]) [ "a"; "b" ]))
      with
      | [ Tree_element { children; _ } ] ->
          check "El.indexed: row i gets the key i"
            (List.map (function Tree_element { key; _ } -> key | _ -> None) children
            = [ Some "0"; Some "1" ])
      | _ -> check "El.indexed: renders the rows" false)

let families () =
  let made = Stdlib.ref 0 in
  let count_atom = Uuu.atom 1 in
  let family, remove =
    Uuu.atom_family (fun (i, name) ->
        incr made;
        Uuu.read_atom (fun () -> (i * Uuu.get_atom count_atom, name)))
  in
  test (fun () ->
      check "atom_family: the same param gives the same atom"
        (family (1, "a") == family (1, "a") && !made = 1);
      check "atom_family: params are compared structurally"
        (family (1, String.make 1 'a') == family (1, "a"));
      check "atom_family: another param gives another atom" (family (2, "a") != family (1, "a"));
      check "atom_family: the atom reads as made" (Uuu.get_atom (family (2, "a")) = (2, "a"));
      let before = family (1, "a") in
      remove (1, "a");
      check "atom_family: after remove, a new atom" (family (1, "a") != before))

let no_interleaving () =
  let count_atom = Uuu.atom 0 in
  test (fun () ->
      let go, ready = Eio.Promise.create () in
      let increment () =
        Eio.Promise.await go;
        let count = Uuu.get_atom count_atom in
        Uuu.set_atom count_atom (`Value (count + 1))
      in
      let (_ : unit -> unit) = Uuu.spawn increment in
      let (_ : unit -> unit) = Uuu.spawn increment in
      Eio.Promise.resolve ready ();
      Uuu.settle ();
      check "set_atom: with no wait after get_atom, two actions do not interleave"
        (Uuu.get_atom count_atom = 2));
  test (fun () ->
      Uuu.set_atom count_atom (`Value 0);
      let go, ready = Eio.Promise.create () in
      let increment () =
        Eio.Promise.await go;
        let count = Uuu.get_atom count_atom in
        Eio.Fiber.yield ();
        Uuu.set_atom count_atom (`Value (count + 1))
      in
      let (_ : unit -> unit) = Uuu.spawn increment in
      let (_ : unit -> unit) = Uuu.spawn increment in
      Eio.Promise.resolve ready ();
      Uuu.settle ();
      check "set_atom: a wait between get_atom and set_atom lets another action in"
        (Uuu.get_atom count_atom = 1))

let () =
  Eio_brr.start @@ fun () ->
  List.iter
    (fun f -> f ())
    [
      primitive;
      derived;
      async;
      mount;
      cycle;
      set_in_read;
      stores;
      handler;
      handler_wait;
      handler_failure;
      transition_pending;
      no_flapping;
      write_result;
      diamond;
      get_in_handler;
      transitive_wait;
      reuse;
      testing;
      unwraps;
      trees;
      events;
      families;
      no_interleaving;
      steps;
      first_steps;
      options;
      options_unmounted;
      unwrap_unmount;
      store_reuse;
      fire_more;
      indexed;
    ];
  if !failures > 0 then (
    Printf.printf "%d failed\n" !failures;
    exit 1)
