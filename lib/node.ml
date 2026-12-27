(* The view tree. El and At build it; Render draws it. *)
open Atom

(* A per-case callback. It receives the view transition name and the transition types, is called when the animation starts, and returns a cleanup function. *)
type view_transition_callback = name:string -> types:string list -> unit -> unit

(* An element's view transition (React's ViewTransition). name is the view-transition-name (uuu assigns one if absent).
   enter, exit, share and update are the per-case view-transition-class (share: an element with the same name left and appeared; default: no per-case class is given).
   The on_ fields are per-case callbacks (like React's onEnter). *)
type view_transition = {
  name : string option;
  default : string option;
  enter : string option;
  exit : string option;
  share : string option;
  update : string option;
  on_enter : view_transition_callback option;
  on_exit : view_transition_callback option;
  on_share : view_transition_callback option;
  on_update : view_transition_callback option;
}

(* Attributes. On holds the event name, the addEventListener options, and a function called right away with the element and the event that returns an action to run later.
   Ref is called with the element once it is in the DOM and returns a cleanup function (React's ref). Transition is not a DOM attribute; it goes into style only during a view transition. *)
type attr =
  | Attr of string * string
  | On of {
      name : string;
      capture : bool;
      once : bool;
      passive : bool;
      handle : Jv.t -> Jv.t -> unit -> unit;
    }
  | Ref of (Brr.El.t -> unit -> unit)
  | Transition of view_transition

(* Splice lays out nodes without a wrapper. Raw inserts HTML as is. Keyed attaches a key that pairs the node with the previous draw. Region is redrawn whenever a value read with get inside render changes.
   memo is (function, argument, argument equality): if the function is the same as in the previous draw (==) and the argument is equal, it is not rerun when an outer region redraws. *)
type node =
  | Element of { tag : string; at : attr list; children : node list }
  | Text of string
  | Splice of node list
  | Keyed of string * node
  | Raw of string
  | Region of {
      fallback : node;
      error : exn -> node;
      boundary : bool;
      render : unit -> node;
      memo : (Obj.t * Obj.t * (Obj.t -> Obj.t -> bool)) option;
    }

(* What memo and similar regions hand to the nearest suspense when they wait or raise. Wait is a function that waits for the atom. *)
type thrown = Wait of (unit -> unit) | Fail of exn

(* A dry run of a view function found an atom that is still computing. *)
exception Pending of (unit -> unit)

(* Dry-runs a view function without touching the DOM. If it reads an atom that is still computing, returns a function that waits for it. Nested regions are dry-run too.
   (View functions only read values, so a dry run changes nothing. start_transition uses this to wait until nothing is pending before redrawing.) *)
let rec pending_of store render =
  match
    Eio.Fiber.with_binding reading () @@ fun () ->
    match render () with
    | node -> node
    | effect Get read, k -> (
        let state = state_of store read in
        state.start ();
        match state.value with
        | None -> Effect.Deep.discontinue k (Failure "read an atom that has no value yet")
        | Some promise -> (
            match Eio.Promise.peek promise with
            | Some (Ok value) -> Effect.Deep.continue k value
            | Some (Error e) -> Effect.Deep.discontinue k e
            | None ->
                Effect.Deep.discontinue k
                  (Pending (fun () -> try ignore (value_of store read) with _ -> ()))))
  with
  | node -> pending_in store node
  | exception Pending wait -> Some wait
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  (* A view function that fails is passed to error when it is drawn. *)
  | exception _ -> None

and pending_in store = function
  | Element { children; _ } | Splice children -> List.find_map (pending_in store) children
  | Keyed (_, node) -> pending_in store node
  | Region { render; _ } -> pending_of store render
  | Text _ | Raw _ -> None
