(* An SPA library using Eio and effects. See uuu.mli for the public API. *)

include Atom
module At = At
module El = El

(* ===== Startup ===== *)

(* Each event action runs in its own fiber, so the next click is accepted without waiting for the previous action to finish (no queueing, as in Jotai).
   Effect handlers do not cross fibers, so the handler is installed per fiber. An exception is only logged to the console and stops nothing else. *)
let run ?(store = default_store) ?(handler = fun f -> f ()) ~view () =
  Eio_brr.start @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  (* Read atom computations and event actions run inside this switch, with the app's handler installed. *)
  store.context <- Some (handler, sw);
  Eio.Fiber.with_binding current_store store @@ fun () ->
  Render.with_brr_dom sw store view @@ fun next ->
  (* In event order, run each action in its own fiber, inside the store that drew the element. *)
  while true do
    let store, action = next () in
    let (_ : unit -> unit) = spawn store action in
    ()
  done

(* ===== Tests ===== *)

(* Run an action in its own fiber in the current store, the same way run runs an event action *)
let spawn action = Atom.spawn (current ()) action

(* Resume from a microtask. The Eio scheduler runs every fiber that can run before it gives the JavaScript turn back,
   so by then no fiber can run any more (fibers waiting on JavaScript, such as timers and fetch, are not waited for) *)
let settle () =
  Eio_js_backend.await
    ~setup:(fun ~resolve ~reject:_ ->
      ignore (Jv.call Jv.global "queueMicrotask" [| Jv.callback ~arity:1 (fun _ -> resolve ()) |]))
    ~cancel:ignore

(* What a first draw of view shows, without the DOM *)
type tree = Render.tree =
  | Tree_element of {
      tag : string;
      key : string option;
      at : (string * string) list;
      on : string list;
      children : tree list;
    }
  | Tree_text of string
  | Tree_raw of string
  | Tree_suspense of { shows : [ `Fallback | `Error of exn | `Content ]; children : tree list }

let render_tree view = Render.render_tree (current ()) view
let fire = Render.fire
