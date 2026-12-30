(* Rendering: put only the diff against the previous tree into the DOM. *)
open Brr
open Atom
open Node

(* An instance: a drawn tree. It holds the DOM nodes and the previously drawn content, and is diffed on the next draw.
   slot is what pairs a child without a key with a previous child (its position before flattening; inside a splice it is a path like "2.0"). *)
type instance =
  | Element_instance of {
      el : Brr.El.t;
      tag : string;
      key : string option;
      slot : string;
      mutable at : attr list;
      mutable children : instance list;
    }
  | Text_instance of { text_node : Brr.El.t; mutable text : string; slot : string }
  | Raw_instance of { raw : string; raw_nodes : Jv.t list; slot : string }
  | Region_instance of region

(* A region. Its content is drawn between two comment markers, first and last (no wrapper element, so it lays out as valid HTML even inside ul or table).
   ns is the namespace of the content elements; store is the store of the atoms read inside. stop stops an in-progress draw and moves its subscriptions to held. held is the previous draw's subscriptions, kept until the new draw finishes (so an atom read after a wait is not unmounted during the wait). scheduled is whether a redraw is pending. *)
and region = {
  ns : string;
  store : store;
  first : Jv.t;
  last : Jv.t;
  mutable render : unit -> node;
  mutable fallback : node;
  mutable error : exn -> node;
  boundary : bool;
  mutable children : instance list;
  mutable stop : unit -> unit;
  mutable held : (unit -> unit) list;
  mutable disposed : bool;
  mutable scheduled : bool;
  mutable memo : (Obj.t * Obj.t * (Obj.t -> Obj.t -> bool)) option;
  key : string option;
  slot : string;
  parent_region : region option;
  mutable drawing : bool;
  mutable drawn : bool;
  mutable urgent : bool;
  mutable thrown : thrown list;
  mutable version : int;
  mutable showing_fallback : bool;
  mutable hidden : (instance list * (unit -> unit)) option;
  mutable failed : bool;
  in_fallback : bool;
  mutable transitions : transition list;
}

(* Raised to stop the previous draw when redrawing. *)
exception Redrawn

(* The attributes put on an element, as (name, value). Several class and style attributes are joined into one *)
let pairs at =
  let attrs =
    List.filter_map
      (function Attr (name, value) when name <> "" -> Some (name, value) | _ -> None)
      at
  in
  let joined name separator =
    match List.filter_map (fun (n, value) -> if n = name then Some value else None) attrs with
    | [] -> []
    | values -> [ (name, String.concat separator values) ]
  in
  joined "class" " " @ joined "style" ";"
  @ List.filter (fun (name, _) -> name <> "class" && name <> "style") attrs

(* What a first draw shows, as a tree without the DOM (Uuu.render_tree, for tests). A suspense whose content waits shows its fallback,
   and one whose content raises shows error; it is kept in the tree with what it shows (Tree_suspense, for comparing with
   no_fallback_again in Uuu.v). Waiting outside any suspense waits for the value; raising outside any suspense raises.
   key is the key of El.key, on the element or on the top elements of the region or splice it wraps. on are the names of the events
   listened to; the handlers are kept apart in handlers (a tree holds no functions, so trees compare with =) *)
type tree =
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

(* The handlers of an element of the last render_tree: its store, whether it is a form control the browser sends no events
   to (disabled, or inside a disabled fieldset), and each handler with its event name and once *)
type listening = {
  drawn_in : store;
  blocked : bool;
  mutable handles : (string * bool * (Jv.t -> Jv.t -> unit -> unit)) list;
}

(* The elements of the last render_tree that listen to events (looked up with ==) *)
let handlers : (tree * listening) list Stdlib.ref = Stdlib.ref []
let form_controls = [ "button"; "input"; "select"; "textarea"; "option"; "optgroup"; "fieldset" ]

let read_view store render =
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

(* key is the key of the El.key around the node (given to its top elements); in_disabled is whether it is inside a disabled
   fieldset. A suspense whose content waits or raises drops the handlers its content registered *)
let rec trees ?key ~in_disabled store = function
  | Element { tag; at; children } ->
      let handles =
        List.filter_map
          (function On { name; once; handle; _ } -> Some (name, once, handle) | _ -> None)
          at
      in
      let at = pairs at in
      let disabled_attr = List.mem_assoc "disabled" at in
      let control = List.mem tag form_controls in
      let tree =
        Tree_element
          {
            tag;
            key;
            at;
            on = List.sort_uniq String.compare (List.map (fun (name, _, _) -> name) handles);
            children =
              List.concat_map
                (trees ~in_disabled:(in_disabled || (tag = "fieldset" && disabled_attr)) store)
                children;
          }
      in
      if handles <> [] then
        handlers :=
          (tree, { drawn_in = store; blocked = control && (disabled_attr || in_disabled); handles })
          :: !handlers;
      [ tree ]
  | Text text -> [ Tree_text text ]
  | Raw raw -> [ Tree_raw raw ]
  | Splice nodes -> List.concat_map (trees ?key ~in_disabled store) nodes
  | Keyed (key, node) -> trees ~key ~in_disabled store node
  | Region { boundary = false; render; _ } -> trees ?key ~in_disabled store (read_view store render)
  | Region { fallback; error; render; _ } -> (
      let registered = !handlers in
      match trees ?key ~in_disabled store (read_view store render) with
      | children -> [ Tree_suspense { shows = `Content; children } ]
      | exception Pending _ ->
          handlers := registered;
          [ Tree_suspense { shows = `Fallback; children = trees ?key ~in_disabled store fallback } ]
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e ->
          handlers := registered;
          [ Tree_suspense { shows = `Error e; children = trees ?key ~in_disabled store (error e) } ]
      )

let rec render_tree store view =
  handlers := [];
  match trees ~in_disabled:false store (read_view store view) with
  | trees -> trees
  | exception Pending wait ->
      wait ();
      render_tree store view

(* Dispatch an event to an element of the last render_tree, as a real event does: call each handler's synchronous part with the event
   (an exception is printed to the console and the other handlers still run), then run the returned actions in their own fibers in
   the store that drew it. A once handler is removed after it is called. The default event has a type and does-nothing
   preventDefault and stopPropagation. As in the browser, a disabled form control (or one in a disabled fieldset) gets no events *)
let fire ?event tree name =
  match (tree, List.assq_opt tree !handlers) with
  | Tree_element { on; _ }, Some listening when List.mem name on ->
      if not listening.blocked then (
        let event =
          match event with
          | Some event -> event
          | None ->
              let nothing = Jv.callback ~arity:1 (fun _ -> ()) in
              Jv.obj
                [|
                  ("type", Jv.of_string name);
                  ("preventDefault", nothing);
                  ("stopPropagation", nothing);
                |]
        in
        let called = List.filter (fun (n, _, _) -> n = name) listening.handles in
        listening.handles <-
          List.filter
            (fun ((_, once, _) as h) -> not (once && List.memq h called))
            listening.handles;
        List.iter
          (fun (_, _, handle) ->
            match handle Jv.null event with
            | action -> ignore (spawn listening.drawn_in action : unit -> unit)
            | exception e ->
                Console.error
                  [
                    Jstr.v
                      ("exception in the synchronous part of an event handler (call Uuu.get_atom \
                        and Uuu.set_atom inside the returned action): " ^ message_of e);
                  ])
          called)
  | _ ->
      invalid_arg
        ("Uuu.fire: the element does not listen to " ^ name ^ " in the last Uuu.render_tree")

(* The region currently being put (the outer region of regions created inside), and whether its redraw is a non-transition update (inner regions are redrawn the same way). *)
let current_region = Stdlib.ref None
let current_urgent = Stdlib.ref false

(* Whether the current put is a fallback. Regions inside a fallback pass waits and exceptions to the outer suspense, not to that suspense (as in React). *)
let current_in_fallback = Stdlib.ref false

(* Regions waiting for a redraw, and whether the fiber that redraws them in a batch has been started. *)
let dirty = Stdlib.ref []
let flush_scheduled = Stdlib.ref false

(* Depth in the DOM. Used to redraw outer regions first. *)
let depth node =
  let rec count node n =
    if Jv.is_null node || Jv.is_undefined node then n else count (Jv.get node "parentNode") (n + 1)
  in
  count node 0

let document () = Jv.get Jv.global "document"

(* A comment node placed as a region marker. *)
let marker () = Jv.call (document ()) "createComment" [| Jv.of_string "uuu" |]

(* Element namespaces. As in the HTML parser, svg and math contents use their own namespaces, and svg foreignObject contents go back to HTML. *)
let html_ns = "http://www.w3.org/1999/xhtml"
let svg_ns = "http://www.w3.org/2000/svg"
let mathml_ns = "http://www.w3.org/1998/Math/MathML"

(* Opens splices, lays children out in one list, and gives each a slot. Keys go on elements and regions, so a key on anything else (text, Raw, splices) wraps it in a region.
   An empty splice (El.void etc.) still takes a slot, so showing or hiding a child conditionally does not change the slots of the children after it (like React's null). *)
let rec flatten slot = function
  | Splice nodes ->
      List.concat_map
        (fun (i, node) -> flatten (slot ^ "." ^ string_of_int i) node)
        (List.mapi (fun i node -> (i, node)) nodes)
  | Keyed (key, node) -> (
      match flatten slot node with
      | [ (_, ((Element _ | Region _) as node)) ] -> [ (slot, Keyed (key, node)) ]
      | pairs ->
          [
            ( slot,
              Keyed
                ( key,
                  Region
                    {
                      fallback = Splice [];
                      error = (fun _ -> Splice []);
                      boundary = false;
                      render = (fun () -> Splice (List.map snd pairs));
                      memo = None;
                    } ) );
          ])
  | node -> [ (slot, node) ]

(* Flattens a list of children. The slot of the i-th child is i.
   List.concat is not tail-recursive and overflows the stack with many children (10,000 rows etc.), so the tail-recursive List.concat_map is used. *)
let flatten_children children =
  List.concat_map
    (fun (i, child) -> flatten (string_of_int i) child)
    (List.mapi (fun i child -> (i, child)) children)

(* The key that pairs an instance with the previous draw, and its slot when there is no key. *)
let instance_key = function
  | Element_instance { key; _ } -> key
  | Region_instance region -> region.key
  | Text_instance _ | Raw_instance _ -> None

let instance_slot = function
  | Element_instance { slot; _ } | Text_instance { slot; _ } | Raw_instance { slot; _ } -> slot
  | Region_instance region -> region.slot

(* The DOM nodes of an instance. For a region: its two markers and the content between them. *)
let rec nodes_of = function
  | Element_instance { el; _ } -> [ Brr.El.to_jv el ]
  | Text_instance { text_node; _ } -> [ Brr.El.to_jv text_node ]
  | Raw_instance { raw_nodes; _ } -> raw_nodes
  | Region_instance region ->
      let hidden = match region.hidden with Some (hidden, _) -> hidden | None -> [] in
      (region.first :: List.concat_map nodes_of (hidden @ region.children)) @ [ region.last ]

(* Whether each child is in the longest increasing subsequence of previous positions (-1 is a new child). tails.(k) is the last child of the subsequence of length k + 1; previous is the child before it in its subsequence. *)
let longest_increasing indexes =
  let n = Array.length indexes in
  let tails = Array.make n 0 in
  let previous = Array.make n (-1) in
  let length = Stdlib.ref 0 in
  Array.iteri
    (fun i index ->
      if index >= 0 then (
        (* Find the shortest subsequence whose last position is >= index. *)
        let low = Stdlib.ref 0 in
        let high = Stdlib.ref !length in
        while !low < !high do
          let middle = (!low + !high) / 2 in
          if indexes.(tails.(middle)) < index then low := middle + 1 else high := middle
        done;
        if !low > 0 then previous.(i) <- tails.(!low - 1);
        tails.(!low) <- i;
        if !low = !length then incr length))
    indexes;
  let stays = Array.make n false in
  (if !length > 0 then
     let i = Stdlib.ref tails.(!length - 1) in
     while !i >= 0 do
       stays.(!i) <- true;
       i := previous.(!i)
     done);
  stays

(* Hides the previous content during a wait without discarding it (as in React's Suspense: elements get display: none !important, text nodes are emptied).
   Shows the fallback while keeping typed values and scroll positions, and restores them once the wait ends. Returns the restore function. *)
let hide nodes =
  let display = Jv.of_string "display" in
  let restores =
    List.filter_map
      (fun node ->
        match Jv.to_int (Jv.get node "nodeType") with
        (* Element *)
        | 1 ->
            let style = Jv.get node "style" in
            let value = Jv.call style "getPropertyValue" [| display |] in
            let priority = Jv.call style "getPropertyPriority" [| display |] in
            ignore
              (Jv.call style "setProperty"
                 [| display; Jv.of_string "none"; Jv.of_string "important" |]);
            Some
              (fun () ->
                if Jv.to_string value = "" then
                  ignore (Jv.call style "removeProperty" [| display |])
                else ignore (Jv.call style "setProperty" [| display; value; priority |]))
        (* Text node *)
        | 3 ->
            let text = Jv.get node "nodeValue" in
            Jv.set node "nodeValue" (Jv.of_string "");
            Some (fun () -> Jv.set node "nodeValue" text)
        | _ -> None)
      nodes
  in
  fun () -> List.iter (fun restore -> restore ()) restores

(* Tells the transitions waiting on this region that it finished drawing (or was removed). Resets the pending of Uuu.transition. *)
let release_transitions region =
  let transitions = region.transitions in
  region.transitions <- [];
  List.iter (fun transition -> transition.add region.store (-1)) transitions

(* Elements with El.view_transition, with their view transition and the name uuu assigned (kept only while in the DOM). *)
let view_transitions = Jv.new' (Jv.get Jv.global "Map") [||]
let next_view_transition = Stdlib.ref 0

(* Updates the tracked view transition of an element. Each element has one name that does not change across redraws. Does nothing if neither the previous attributes old_at nor at have one
   (no JS calls for elements without a view transition). *)
let track_view_transition el old_at at =
  let el_jv = Brr.El.to_jv el in
  match List.find_map (function Transition transition -> Some transition | _ -> None) at with
  | Some transition ->
      let auto =
        let old = Jv.call view_transitions "get" [| el_jv |] in
        if Jv.is_undefined old then (
          incr next_view_transition;
          "uuu-" ^ string_of_int !next_view_transition)
        else snd (Jv.Id.of_jv old : view_transition * string)
      in
      ignore (Jv.call view_transitions "set" [| el_jv; Jv.Id.to_jv (transition, auto) |])
  | None ->
      if List.exists (function Transition _ -> true | _ -> false) old_at then
        ignore (Jv.call view_transitions "delete" [| el_jv |])

(* At.ref cleanups (kept only while the element is in the DOM), and the elements and refs to call once they are in the DOM. *)
let refs = Jv.new' (Jv.get Jv.global "WeakMap") [||]

(* Refs to call once the elements are in the DOM. None: the element has no ref any more (cancels an earlier entry) *)
let pending_refs : (Brr.El.t * (Brr.El.t -> unit -> unit) option) list Stdlib.ref = Stdlib.ref []
let ref_of at = List.find_map (function Ref f -> Some f | _ -> None) at

(* Calls the ref cleanup. *)
let detach_ref el =
  let el_jv = Brr.El.to_jv el in
  let cleanup = Jv.call refs "get" [| el_jv |] in
  if not (Jv.is_undefined cleanup) then (
    ignore (Jv.call refs "delete" [| el_jv |]);
    try (Jv.Id.of_jv cleanup : unit -> unit) ()
    with e -> Console.error [ Jstr.v ("exception in ref cleanup: " ^ message_of e) ])

(* Reattaches an element's ref. Does nothing if it is the same function (==). If it changed, calls the previous cleanup; the new ref is called once the element is in the DOM.
   (As in React, a function written inline is a new function on every draw, so it is called again on every draw.) *)
let track_ref el old_at at =
  match (ref_of old_at, ref_of at) with
  | Some old, Some f when old == f -> ()
  | old, f ->
      if Option.is_some old then detach_ref el;
      if Option.is_some old || Option.is_some f then pending_refs := (el, f) :: !pending_refs

(* Calls pending refs, children first (as in React). Skips elements not in the DOM (removed before being placed). Only the
   latest entry of an element counts (restored content is queued with its previous ref, then the redraw may change it) *)
let attach_refs () =
  let seen = Jv.new' (Jv.get Jv.global "Set") [||] in
  let pending =
    List.fold_left
      (fun pending (el, f) ->
        let el_jv = Brr.El.to_jv el in
        if Jv.to_bool (Jv.call seen "has" [| el_jv |]) then pending
        else (
          ignore (Jv.call seen "add" [| el_jv |]);
          (el, f) :: pending))
      [] !pending_refs
  in
  pending_refs := [];
  List.iter
    (fun (el, f) ->
      match f with
      | Some f when Jv.to_bool (Jv.get (Brr.El.to_jv el) "isConnected") -> (
          match f el with
          | cleanup -> ignore (Jv.call refs "set" [| Brr.El.to_jv el; Jv.Id.to_jv cleanup |])
          | exception e -> Console.error [ Jstr.v ("exception in ref: " ^ message_of e) ])
      | _ -> ())
    pending

(* Calls f on each element with a ref in an instance, children first. Content hidden by an inner region is skipped; that region handles it when it restores. *)
let rec iter_refs f = function
  | Element_instance { el; at; children; _ } ->
      List.iter (iter_refs f) children;
      Option.iter (f el) (ref_of at)
  | Text_instance _ | Raw_instance _ -> ()
  | Region_instance region -> List.iter (iter_refs f) region.children

(* Nesting depth of put. When the outermost put ends (the content is in the DOM), refs are called. *)
let putting = Stdlib.ref 0

(* Updates waiting for a view transition, and the transition types collected so far. Updates that arrive before startViewTransition calls the update callback go into one view transition. *)
let view_transition_queue = Stdlib.ref None

(* Whether updates are being applied inside a view transition update callback. Inner regions redrawn there are applied directly in the same view transition
   (starting a new view transition would make the browser skip the current one). *)
let updating_view_transition = Stdlib.ref false

(* Applies the update f inside a DOM view transition (document.startViewTransition) and waits until it is applied (as in React's ViewTransition; used for transition redraws and suspense reveals).
   If there is no El.view_transition element or the browser has no view transitions, applies it directly. types are the transition types, passed to startViewTransition (so CSS :active-view-transition-type works).
   Before the old view is captured and after the update, sets view-transition-name and view-transition-class on the elements. The old view uses exit. After the update, new elements use enter,
   an element that appears where an element with the same name left uses share (the browser moves it as one element), and a remaining element uses update only if its content or position changed (as in React; otherwise no class is set).
   When the browser starts the animation, calls the per-case callbacks; when it ends, calls their cleanups and restores the style (the app's style is never changed permanently). *)
let with_view_transition sw ~types f =
  let document = document () in
  if
    !updating_view_transition
    || Jv.to_int (Jv.get view_transitions "size") = 0
    || Jv.is_undefined (Jv.get document "startViewTransition")
  then f ()
  else
    let result, resolver = Eio.Promise.create () in
    let run () = Eio.Promise.resolve resolver (try Ok (f ()) with e -> Error e) in
    (match !view_transition_queue with
    | Some (runs, queued_types) ->
        runs := run :: !runs;
        queued_types := List.sort_uniq compare (!queued_types @ types)
    | None ->
        let runs = Stdlib.ref [ run ] in
        let queued_types = Stdlib.ref (List.sort_uniq compare types) in
        view_transition_queue := Some (runs, queued_types);
        Eio.Fiber.fork ~sw (fun () ->
            let restores = Stdlib.ref [] in
            let touched = Jv.new' (Jv.get Jv.global "Set") [||] in
            (* Sets the name and the class returned by class_of on each element. The first time an element is touched, its previous values are saved for restoring. *)
            let name_all class_of =
              Jv.call view_transitions "forEach"
                [|
                  Jv.callback ~arity:2 (fun data el ->
                      let transition, auto = (Jv.Id.of_jv data : view_transition * string) in
                      let style = Jv.get el "style" in
                      let name = Option.value ~default:auto transition.name in
                      let properties = [ "view-transition-name"; "view-transition-class" ] in
                      if not (Jv.to_bool (Jv.call touched "has" [| el |])) then (
                        ignore (Jv.call touched "add" [| el |]);
                        let olds =
                          List.map
                            (fun property ->
                              ( property,
                                Jv.call style "getPropertyValue" [| Jv.of_string property |] ))
                            properties
                        in
                        restores :=
                          (fun () ->
                            List.iter
                              (fun (property, value) ->
                                if Jv.to_string value = "" then
                                  ignore
                                    (Jv.call style "removeProperty" [| Jv.of_string property |])
                                else
                                  ignore
                                    (Jv.call style "setProperty" [| Jv.of_string property; value |]))
                              olds)
                          :: !restores);
                      ignore
                        (Jv.call style "setProperty"
                           [| Jv.of_string "view-transition-name"; Jv.of_string name |]);
                      match class_of el transition name with
                      | Some class_name ->
                          ignore
                            (Jv.call style "setProperty"
                               [| Jv.of_string "view-transition-class"; Jv.of_string class_name |])
                      | None ->
                          ignore
                            (Jv.call style "removeProperty"
                               [| Jv.of_string "view-transition-class" |]));
                |]
              |> ignore
            in
            let or_default (transition : view_transition) = function
              | Some _ as class_name -> class_name
              | None -> transition.default
            in
            (* Element position and size (to detect update). *)
            let rect el =
              let rect = Jv.call el "getBoundingClientRect" [||] in
              List.map (fun key -> Jv.to_float (Jv.get rect key)) [ "x"; "y"; "width"; "height" ]
            in
            Fun.protect ~finally:(fun () -> List.iter (fun restore -> restore ()) !restores)
            @@ fun () ->
            (* Old view: every element is captured with exit. Remember each element's view transition, name and position (to tell share and update apart). *)
            let old_entries = Jv.new' (Jv.get Jv.global "Map") [||] in
            let old_names = Jv.new' (Jv.get Jv.global "Map") [||] in
            name_all (fun el transition name ->
                ignore (Jv.call old_entries "set" [| el; Jv.Id.to_jv (transition, name, rect el) |]);
                ignore (Jv.call old_names "set" [| Jv.of_string name; el |]);
                or_default transition transition.exit);
            let started, start = Fut.create () in
            let updated, update = Fut.create () in
            let update_callback =
              Jv.callback ~arity:1 (fun _ ->
                  start ();
                  Fut.to_promise ~ok:(fun () -> Jv.undefined) (Fut.map Result.ok updated))
            in
            let view_transition =
              Jv.call document "startViewTransition"
                [|
                  (if !queued_types = [] then update_callback
                   else
                     Jv.obj
                       [|
                         ("update", update_callback);
                         ("types", Jv.of_list Jv.of_string !queued_types);
                       |]);
                |]
            in
            Eio_fut.await started;
            view_transition_queue := None;
            (* Also add the types of updates that arrived after capture started. *)
            let browser_types = Jv.get view_transition "types" in
            if not (Jv.is_undefined browser_types) then
              List.iter
                (fun name -> ignore (Jv.call browser_types "add" [| Jv.of_string name |]))
                !queued_types;
            (* Nodes the DOM changed during the update (to detect update). *)
            let observer = Jv.new' (Jv.get Jv.global "MutationObserver") [| Jv.repr ignore |] in
            ignore
              (Jv.call observer "observe"
                 [|
                   Jv.get document "documentElement";
                   Jv.obj
                     [|
                       ("subtree", Jv.true');
                       ("childList", Jv.true');
                       ("attributes", Jv.true');
                       ("characterData", Jv.true');
                     |];
                 |]);
            updating_view_transition := true;
            Fun.protect
              ~finally:(fun () -> updating_view_transition := false)
              (fun () -> List.iter (fun run -> run ()) (List.rev !runs));
            let mutated =
              Jv.to_list
                (fun record -> Jv.get record "target")
                (Jv.call observer "takeRecords" [||])
            in
            ignore (Jv.call observer "disconnect" [||]);
            (* The view after the update. Remember the elements for each case (`Enter etc.) for the callbacks. *)
            let kinds = Stdlib.ref [] in
            let new_names = Jv.new' (Jv.get Jv.global "Set") [||] in
            name_all (fun el transition name ->
                ignore (Jv.call new_names "add" [| Jv.of_string name |]);
                let old = Jv.call old_entries "get" [| el |] in
                let kind, class_name =
                  if not (Jv.is_undefined old) then
                    let _, _, old_rect =
                      (Jv.Id.of_jv old : view_transition * string * float list)
                    in
                    if
                      old_rect <> rect el
                      || List.exists
                           (fun target -> Jv.to_bool (Jv.call el "contains" [| target |]))
                           mutated
                    then (Some `Update, or_default transition transition.update)
                    else (None, None)
                  else
                    let old = Jv.call old_names "get" [| Jv.of_string name |] in
                    if
                      (not (Jv.is_undefined old))
                      && not (Jv.to_bool (Jv.call view_transitions "has" [| old |]))
                    then
                      ( Some `Share,
                        or_default transition
                          (match transition.share with
                          | Some _ as share -> share
                          | None -> transition.enter) )
                    else (Some `Enter, or_default transition transition.enter)
                in
                Option.iter (fun kind -> kinds := (kind, transition, name) :: !kinds) kind;
                class_name);
            (* Removed elements use exit (excluded if an element with the same name appeared, since that is share). *)
            ignore
              (Jv.call old_entries "forEach"
                 [|
                   Jv.callback ~arity:2 (fun data el ->
                       let transition, name, _ =
                         (Jv.Id.of_jv data : view_transition * string * float list)
                       in
                       if
                         (not (Jv.to_bool (Jv.call view_transitions "has" [| el |])))
                         && not (Jv.to_bool (Jv.call new_names "has" [| Jv.of_string name |]))
                       then kinds := (`Exit, transition, name) :: !kinds);
                 |]);
            update ();
            let finished () =
              ignore (Eio_fut.await (Fut.of_promise ~ok:ignore (Jv.get view_transition "finished")))
            in
            (* When the browser starts the animation (ready), call the callbacks; when it ends (finished), call the cleanups. Not called if skipped. *)
            match Eio_fut.await (Fut.of_promise ~ok:ignore (Jv.get view_transition "ready")) with
            | Error _ -> finished ()
            | Ok () ->
                let types = !queued_types in
                let cleanups =
                  List.filter_map
                    (fun (kind, (transition : view_transition), name) ->
                      Option.map
                        (fun callback ->
                          try callback ~name ~types
                          with e ->
                            Console.error
                              [ Jstr.v ("exception in view transition callback: " ^ message_of e) ];
                            fun () -> ())
                        (match kind with
                        | `Enter -> transition.on_enter
                        | `Exit -> transition.on_exit
                        | `Share -> transition.on_share
                        | `Update -> transition.on_update))
                    (List.rev !kinds)
                in
                finished ();
                List.iter
                  (fun cleanup ->
                    try cleanup ()
                    with e ->
                      Console.error
                        [ Jstr.v ("exception in view transition cleanup: " ^ message_of e) ])
                  cleanups));
    match Eio.Promise.await result with Ok value -> value | Error e -> raise e

(* Disposes an instance. Stops the draws of inner regions and unsubscribes them. *)
let rec dispose = function
  | Element_instance { el; at; children; _ } ->
      if List.exists (function Transition _ -> true | _ -> false) at then
        ignore (Jv.call view_transitions "delete" [| Brr.El.to_jv el |]);
      if Option.is_some (ref_of at) then detach_ref el;
      List.iter dispose children
  | Text_instance _ | Raw_instance _ -> ()
  | Region_instance region ->
      region.disposed <- true;
      region.stop ();
      release_transitions region;
      List.iter (fun unsubscribe -> unsubscribe ()) region.held;
      region.held <- [];
      Option.iter (fun (hidden, _) -> List.iter dispose hidden) region.hidden;
      List.iter dispose region.children

(* Each element's event listeners and handlers (gone with the element). *)
let listeners = Jv.new' (Jv.get Jv.global "WeakMap") [||]

(* A stream of actions from events on elements with handlers, with the store to run them in, in event order. *)
let actions = Eio.Stream.create max_int

(* Applies the attribute diff. Attributes are set as in HTML; class and style, as in htmlit, are joined into one when given more than once.
   type is set first and src last (the HTML parser sets them all at once, so an input value or img loading/srcset never comes after src).
   xlink:, xml: and xmlns inside svg and math are set in their own namespaces, as in the HTML parser. Attributes that cannot be set (invalid characters in the name etc.) are logged to the console and skipped.
   Events are listened to with a real listener per element (they propagate as in the DOM). *)
let set_attrs el_ns el old_at at =
  let el_jv = Brr.El.to_jv el in
  let attr_ns name =
    if el_ns = html_ns then None
    else if String.starts_with ~prefix:"xlink:" name then Some "http://www.w3.org/1999/xlink"
    else if String.starts_with ~prefix:"xml:" name then Some "http://www.w3.org/XML/1998/namespace"
    else if name = "xmlns" || String.starts_with ~prefix:"xmlns:" name then
      Some "http://www.w3.org/2000/xmlns/"
    else None
  in
  let set name value =
    try
      match (attr_ns name, value) with
      | None, Some value ->
          ignore (Jv.call el_jv "setAttribute" [| Jv.of_string name; Jv.of_string value |])
      | None, None -> ignore (Jv.call el_jv "removeAttribute" [| Jv.of_string name |])
      | Some ns, Some value ->
          ignore
            (Jv.call el_jv "setAttributeNS"
               [| Jv.of_string ns; Jv.of_string name; Jv.of_string value |])
      | Some ns, None ->
          let local =
            match String.index_opt name ':' with
            | Some i -> String.sub name (i + 1) (String.length name - i - 1)
            | None -> name
          in
          ignore (Jv.call el_jv "removeAttributeNS" [| Jv.of_string ns; Jv.of_string local |])
    with Jv.Error e -> Console.error [ Jstr.v ("cannot set attribute " ^ name ^ ":"); e ]
  in
  let olds = pairs old_at in
  let rank (name, _) = match name with "type" -> 0 | "src" -> 2 | _ -> 1 in
  let news = List.stable_sort (fun a b -> compare (rank a) (rank b)) (pairs at) in
  List.iter (fun (name, _) -> if not (List.mem_assoc name news) then set name None) olds;
  List.iter
    (fun (name, value) -> if List.assoc_opt name olds <> Some value then set name (Some value))
    news;
  (* Handlers are grouped into a list per name and options, stored in the per-element table (the listeners WeakMap). One listener is added per name and options, and it calls the whole list in written order
     (a redraw only swaps the list). Listeners for removed handlers are removed. No uuu properties are added to the element.
     The browser removes once listeners, so they are not added again until the attribute is removed and added back. *)
  let handlers at =
    List.filter_map
      (function
        | On { name; capture; once; passive; handle } ->
            let flag on letter = if on then letter else "" in
            Some
              ( name ^ " " ^ flag capture "c" ^ flag once "o" ^ flag passive "p",
                ((name, Ev.listen_opts ~capture ~once ~passive ()), handle) )
        | Attr _ | Ref _ | Transition _ -> None)
      at
  in
  match (handlers old_at, handlers at) with
  | [], [] -> ()
  | olds, news ->
      let entry =
        let entry = Jv.call listeners "get" [| el_jv |] in
        if Jv.is_undefined entry then (
          let entry = Jv.obj [||] in
          ignore (Jv.call listeners "set" [| el_jv; entry |]);
          entry)
        else entry
      in
      List.iter
        (fun (name, _) ->
          if not (List.mem_assoc name news) then (
            let listener = Jv.get entry ("listen " ^ name) in
            if not (Jv.is_undefined listener) then Ev.unlisten (Jv.Id.of_jv listener);
            Jv.delete entry ("listen " ^ name);
            Jv.delete entry ("on " ^ name)))
        olds;
      List.iter
        (fun (name, ((type_name, opts), _)) ->
          Jv.set entry ("on " ^ name)
            (Jv.Id.to_jv
               (List.filter_map
                  (fun (n, (_, handle)) -> if n = name then Some handle else None)
                  news));
          if Jv.is_undefined (Jv.get entry ("listen " ^ name)) then
            (* Actions run in the store that drew this element. *)
            let store = current () in
            let listener =
              Ev.listen ~opts
                (Ev.Type.void (Jstr.v type_name))
                (fun ev ->
                  let handles =
                    (Jv.Id.of_jv (Jv.get entry ("on " ^ name))
                      : (Jv.t -> Jv.t -> unit -> unit) list)
                  in
                  let ev = Jv.Id.to_jv ev in
                  (* Event data (dataTransfer, currentTarget etc.), preventDefault and stopPropagation are usable only while the event is dispatching,
                     so the synchronous part is called here, and the returned action runs later in another fiber. *)
                  List.iter
                    (fun handle ->
                      match handle el_jv ev with
                      | action -> Eio.Stream.add actions (store, action)
                      | exception e ->
                          Console.error
                            [
                              Jstr.v
                                ("exception in the synchronous part of an event handler (call \
                                  Uuu.get_atom and Uuu.set_atom inside the returned action): "
                               ^ message_of e);
                            ])
                    handles)
                (Brr.El.as_target el)
            in
            Jv.set entry ("listen " ^ name) (Jv.Id.to_jv listener))
        (* One listener per name and options, in the order of first appearance. *)
        (List.rev
           (List.fold_left
              (fun firsts ((name, _) as pair) ->
                if List.mem_assoc name firsts then firsts else pair :: firsts)
              [] news))

(* The muted attribute on video and audio mutes it if present at creation (the HTML parser creates elements with their attributes, so do the same after createElement).
   Other attributes are only set; the current input values (value, checked etc.) are not touched (as in HTML, attributes are initial values). *)
let mute_on_create el tag at =
  if
    (tag = "audio" || tag = "video")
    && List.exists (function Attr ("muted", _) -> true | _ -> false) at
  then Jv.set (Brr.El.to_jv el) "muted" Jv.true'

(* A tr written directly inside table is wrapped in tbody, as in the HTML parser (consecutive tr go into one tbody). *)
let implied_tbody children =
  let is_tr = function
    | _, (Element { tag = "tr"; _ } | Keyed (_, Element { tag = "tr"; _ })) -> true
    | _ -> false
  in
  let rec group = function
    | [] -> []
    | ((slot, _) as pair) :: _ as pairs when is_tr pair ->
        let rec split rows = function
          | pair :: rest when is_tr pair -> split (snd pair :: rows) rest
          | rest -> (List.rev rows, rest)
        in
        let rows, rest = split [] pairs in
        (slot, Element { tag = "tbody"; at = []; children = rows }) :: group rest
    | pair :: rest -> pair :: group rest
  in
  group children

(* The namespace of an element and of its children. *)
let namespaces ns tag =
  let ns = match tag with "svg" -> svg_ns | "math" -> mathml_ns | _ -> ns in
  (ns, if ns = svg_ns && tag = "foreignObject" then html_ns else ns)

(* Element names inside HTML are lowercased, as in the HTML parser (inside svg and math, case is kept). *)
let normalize ns tag = if ns = html_ns then String.lowercase_ascii tag else tag

(* The node that holds the children, and the children. template children go into content, and a tr written directly in table is wrapped in tbody (both as in the HTML parser). *)
let children_of el el_ns tag children =
  let children = flatten_children children in
  if el_ns <> html_ns then (Brr.El.to_jv el, children)
  else if tag = "template" then (Jv.get (Brr.El.to_jv el) "content", children)
  else if tag = "table" then (Brr.El.to_jv el, implied_tbody children)
  else (Brr.El.to_jv el, children)

(* Draws a new tree. ns is the namespace of elements in the parent. *)
let rec create sw ns ?key ~slot = function
  | Text text -> Text_instance { text_node = Brr.El.txt' text; text; slot }
  | Element { tag; at; children } ->
      let tag = normalize ns tag in
      let el_ns, children_ns = namespaces ns tag in
      let el =
        Brr.El.of_jv
          (Jv.call (document ()) "createElementNS" [| Jv.of_string el_ns; Jv.of_string tag |])
      in
      set_attrs el_ns el [] at;
      track_view_transition el [] at;
      let parent, children = children_of el el_ns tag children in
      let instances = patch_children sw children_ns parent Jv.null [] children in
      mute_on_create el tag at;
      track_ref el [] at;
      Element_instance { el; tag; key; slot; at; children = instances }
  | Splice _ -> invalid_arg "Splice must be flattened before drawing"
  | Keyed (_, node) -> create sw ns ?key ~slot node
  | Raw raw ->
      (* Parse as HTML and lay out the resulting nodes. Inside svg and math, parse as if written inside them (as in the HTML parser, scripts inside do not run). *)
      let template = Jv.call (document ()) "createElement" [| Jv.of_string "template" |] in
      let wrapper =
        if ns = svg_ns then Some "svg" else if ns = mathml_ns then Some "math" else None
      in
      Jv.set template "innerHTML"
        (Jv.of_string
           (match wrapper with Some tag -> "<" ^ tag ^ ">" ^ raw ^ "</" ^ tag ^ ">" | None -> raw));
      let content = Jv.get template "content" in
      let container = if Option.is_some wrapper then Jv.get content "firstChild" else content in
      let raw_nodes =
        Jv.to_list Fun.id
          (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.get container "childNodes" |])
      in
      Raw_instance { raw; raw_nodes; slot }
  | Region { fallback; error; boundary; render; memo } ->
      (* The two markers live in a DocumentFragment until placed in the parent (the content is drawn meanwhile). *)
      let first = marker () in
      let last = marker () in
      let fragment = Jv.call (document ()) "createDocumentFragment" [||] in
      ignore (Jv.call fragment "append" [| first; last |]);
      let region =
        {
          ns;
          store = current ();
          first;
          last;
          render;
          fallback;
          error;
          boundary;
          children = [];
          stop = (fun () -> ());
          held = [];
          disposed = false;
          scheduled = false;
          memo;
          key;
          slot;
          parent_region = !current_region;
          drawing = false;
          drawn = false;
          urgent = false;
          thrown = [];
          version = 0;
          showing_fallback = false;
          hidden = None;
          failed = false;
          in_fallback = !current_in_fallback;
          transitions = [];
        }
      in
      draw sw region;
      Region_instance region

(* Applies the diff of a new tree to a previously drawn tree. Recreates it if the shape differs. *)
and patch sw ns ?key ~slot instance node =
  match (instance, node) with
  | _, Keyed (_, node) -> patch sw ns ?key ~slot instance node
  | Text_instance text_instance, Text text ->
      if text_instance.text <> text then (
        Jv.set (Brr.El.to_jv text_instance.text_node) "nodeValue" (Jv.of_string text);
        text_instance.text <- text);
      instance
  | Element_instance element, Element { tag; at; children }
    when element.tag = normalize ns tag && element.key = key ->
      let el_ns, children_ns = namespaces ns element.tag in
      set_attrs el_ns element.el element.at at;
      track_view_transition element.el element.at at;
      let parent, children = children_of element.el el_ns element.tag children in
      element.children <- patch_children sw children_ns parent Jv.null element.children children;
      track_ref element.el element.at at;
      element.at <- at;
      instance
  | Raw_instance { raw = old_raw; _ }, Raw raw when old_raw = raw -> instance
  (* Keep the region and redraw it with the new content. If the memo function and argument are the same as before, it is not rerun
     (a closure over outer values is a new function on every draw, so it is redrawn, not skipped). *)
  | Region_instance region, Region { fallback; error; boundary; render; memo }
    when region.key = key && region.boundary = boundary ->
      (match (region.memo, memo) with
      | Some (old_render, old_arg, _), Some (new_render, new_arg, equal)
        when old_render == new_render && equal old_arg new_arg && not region.scheduled ->
          ()
      | _ ->
          region.render <- render;
          region.fallback <- fallback;
          region.error <- error;
          region.memo <- memo;
          (* Even if the outer region redraws on an urgent update, a region waiting on a transition keeps its previous content and waits
             (redrawing the outer region for the pending of Uuu.transition does not swap the content for the fallback either). *)
          if !current_urgent && region.transitions = [] then region.urgent <- true;
          draw sw region);
      instance
  | _ ->
      dispose instance;
      create sw ns ?key ~slot node

(* Applies the diff of children. ns is the namespace of child elements. nodes are the children with slots (the result of flatten). Children go in parent before stop (at the end if stop is null).
   Nodes uuu did not place (added by other scripts etc.) are left in place.
   Children with a key are paired with previous children by key, others by slot (as in React: a child shown conditionally keeps later children paired; both cost time linear in the number of children).
   Unpaired previous children are disposed and removed, and the DOM moves only where the order differs (nodes not moved keep focus etc.). *)
and patch_children sw ns parent stop olds nodes =
  (* Give previous children their previous positions. Look them up by key or slot, and remove them once paired (with a duplicate key, the later one is recreated). *)
  let olds = List.mapi (fun index old -> (index, old)) olds in
  let keyed = Hashtbl.create 16 in
  let unkeyed = Hashtbl.create 16 in
  List.iter
    (fun (index, old) ->
      match instance_key old with
      | Some key -> Hashtbl.add keyed key (index, old)
      | None -> Hashtbl.replace unkeyed (instance_slot old) (index, old))
    (List.rev olds);
  (* Dispose a previous child and remove it from the DOM. *)
  let remove old =
    dispose old;
    List.iter (fun node -> ignore (Jv.call node "remove" [||])) (nodes_of old)
  in
  (* New children, and the previous position of the paired child (-1 for recreated children). *)
  let instances =
    List.map
      (fun (slot, node) ->
        let key = match node with Keyed (key, _) -> Some key | _ -> None in
        let table, id = match key with Some key -> (keyed, key) | None -> (unkeyed, slot) in
        let old = Hashtbl.find_opt table id in
        Hashtbl.remove table id;
        match old with
        | Some (index, old) ->
            let instance = patch sw ns ?key ~slot old node in
            if instance != old then (
              remove old;
              (instance, -1))
            else (instance, index)
        | None -> (create sw ns ?key ~slot node, -1))
      nodes
  in
  Hashtbl.iter (fun _ (_, old) -> remove old) keyed;
  Hashtbl.iter (fun _ (_, old) -> remove old) unkeyed;
  (* Children in the longest increasing subsequence of previous positions stay; only the others are inserted, from the back (moving one child to an end moves only that one). *)
  let instances = Array.of_list instances in
  let stays = longest_increasing (Array.map snd instances) in
  let anchor = Stdlib.ref stop in
  (* Existing children are moved with moveBefore when available (keeps focus, iframes, playing video etc.). New children, or when moving fails, use insertBefore. *)
  let can_move = not (Jv.is_undefined (Jv.get parent "moveBefore")) in
  for i = Array.length instances - 1 downto 0 do
    let nodes = nodes_of (fst instances.(i)) in
    if not stays.(i) then
      List.iter
        (fun node ->
          let insert () = ignore (Jv.call parent "insertBefore" [| node; !anchor |]) in
          if can_move && snd instances.(i) >= 0 then
            try ignore (Jv.call parent "moveBefore" [| node; !anchor |])
            with Jv.Error _ -> insert ()
          else insert ())
        nodes;
    match nodes with first :: _ -> anchor := first | [] -> ()
  done;
  Array.to_list (Array.map fst instances)

(* Notifications redraw each region once, outer regions first, after the current work yields (consecutive sets are batched, and read atoms recompute before drawing.
   If redrawing an outer region redrew an inner one, the inner one is not redrawn again). *)
and schedule sw region =
  (match Eio.Fiber.get current_transition with
  | Some transition ->
      (* Do not finish the transition until the region has drawn. *)
      if not (List.memq transition region.transitions) then (
        transition.add region.store 1;
        region.transitions <- transition :: region.transitions)
  | None | (exception Effect.Unhandled _) -> region.urgent <- true);
  if not region.scheduled then (
    region.scheduled <- true;
    dirty := region :: !dirty;
    if not !flush_scheduled then (
      flush_scheduled := true;
      Eio.Fiber.fork ~sw (fun () ->
          (* The drawing fiber does not inherit the transition. *)
          Eio.Fiber.without_binding current_transition @@ fun () ->
          Eio.Fiber.yield ();
          flush_scheduled := false;
          let regions =
            List.map snd
              (List.stable_sort
                 (fun (a, _) (b, _) -> compare a b)
                 (List.map (fun region -> (depth region.first, region)) !dirty))
          in
          dirty := [];
          (* If an outer region is drawing, it redraws this one when it finishes, so do not draw here (keep it pending). *)
          let rec outer_drawing region =
            match region.parent_region with
            | Some outer -> outer.drawing || outer_drawing outer
            | None -> false
          in
          let draw_unless_outer_drawing region =
            if outer_drawing region then region.scheduled <- true else draw sw region
          in
          (* Regions redrawn only by updates inside start_transition are drawn together. Dry-run their view functions without touching the DOM, wait until no atom is still computing,
             then draw them in one go (as in React's startTransition, shown at once). Regions redrawn or removed during the wait are not drawn. *)
          let urgent, transitional =
            List.partition (fun region -> region.urgent || not region.drawn) regions
          in
          List.iter (fun region -> if region.scheduled then draw_unless_outer_drawing region) urgent;
          if transitional <> [] then (
            let versions =
              List.map
                (fun region ->
                  region.scheduled <- false;
                  (region, region.version))
                transitional
            in
            let live () =
              List.filter_map
                (fun (region, version) ->
                  if (not region.disposed) && region.version = version then Some region else None)
                versions
            in
            let rec wait () =
              match
                List.find_map (fun region -> pending_of region.store region.render) (live ())
              with
              | Some wait_atom ->
                  wait_atom ();
                  wait ()
              | None -> ()
            in
            wait ();
            List.iter draw_unless_outer_drawing (live ())))))

(* Draws a region. render runs in another fiber, subscribes to the atoms read with get inside, and redraws when they change.
   The fallback is shown only when it blocks (waiting for a value still computing). But if it was drawn before and is redrawn only by updates inside start_transition,
   the previous content stays (as in React's startTransition). Non-suspense regions such as memo are not boundaries; they pass waits and exceptions to the nearest suspense
   (as in React's memo. Without a suspense, the previous content stays during a wait, and exceptions go to error). *)
and draw sw region =
  region.scheduled <- false;
  region.stop ();
  (* A suspense that caught an exception stays on error until recreated (as in React's ErrorBoundary; recreate it with Brr.El.key to recover). *)
  if region.disposed || region.failed then release_transitions region
  else (
    region.drawing <- true;
    region.version <- region.version + 1;
    let urgent = region.urgent in
    region.urgent <- false;
    let keep = region.drawn && not urgent in
    (* Whether it was stopped, and whether it finished. After finishing, do not cancel (the cancel context is no longer usable). *)
    let stopped = Stdlib.ref false in
    let finished = Stdlib.ref false in
    let cancel_draw = Stdlib.ref (fun () -> ()) in
    let unsubscribes = Stdlib.ref [] in
    region.stop <-
      (fun () ->
        stopped := true;
        if not !finished then !cancel_draw ();
        region.held <- !unsubscribes @ region.held;
        unsubscribes := []);
    (* Subscribe to the atoms read. Reading one several times subscribes once (read ids are looked up in a Hashtbl). *)
    let seen = Ids.create 8 in
    let track : type v a r. (v, a, r) atom -> unit =
     fun read ->
      if (not !stopped) && not (Ids.mem seen read.id) then (
        Ids.replace seen read.id ();
        let subscriber = listener (fun () -> if not !stopped then schedule sw region) in
        unsubscribes := subscribe region.store read subscriber :: !unsubscribes)
    in
    (* Draw the content between the markers. The parent is looked up at put time (the markers move from the DocumentFragment to the parent).
       A stopped draw does not put (a stopped draw keeps running until it reaches a wait). *)
    let put ?(fallback = false) node =
      if not !stopped then (
        (* When showing the fallback, hide the previous content; when showing content, remove the fallback and restore the hidden content (the diff is applied on top of it). *)
        (match (fallback, region.showing_fallback, region.hidden) with
        (* Refs of the hidden content get their cleanups called, and are called again on restore (as in React's Suspense). *)
        | true, false, None when region.children <> [] ->
            List.iter (iter_refs (fun el _ -> detach_ref el)) region.children;
            let restore = hide (List.concat_map nodes_of region.children) in
            region.hidden <- Some (region.children, restore);
            region.children <- []
        | false, true, Some (hidden, restore) ->
            List.iter
              (fun instance ->
                dispose instance;
                List.iter (fun node -> ignore (Jv.call node "remove" [||])) (nodes_of instance))
              region.children;
            restore ();
            List.iter (iter_refs (fun el f -> pending_refs := (el, Some f) :: !pending_refs)) hidden;
            region.children <- hidden;
            region.hidden <- None
        (* The first reveal: remove the fallback, and draw the content anew (as in React, the content does not reuse the fallback) *)
        | false, true, None ->
            List.iter
              (fun instance ->
                dispose instance;
                List.iter (fun node -> ignore (Jv.call node "remove" [||])) (nodes_of instance))
              region.children;
            region.children <- []
        | _ -> ());
        region.showing_fallback <- fallback;
        region.drawn <- true;
        let outer = !current_region in
        let outer_urgent = !current_urgent in
        let outer_in_fallback = !current_in_fallback in
        current_region := Some region;
        current_urgent := urgent;
        current_in_fallback := fallback;
        incr putting;
        ( Fun.protect ~finally:(fun () ->
              decr putting;
              current_region := outer;
              current_urgent := outer_urgent;
              current_in_fallback := outer_in_fallback)
        @@ fun () ->
          region.children <-
            patch_children sw region.ns
              (Jv.get region.first "parentNode")
              region.last region.children (flatten "0" node) );
        if !putting = 0 then attach_refs ())
    in
    (* Pass to the nearest suspense. If it is drawing, it handles it when it finishes; otherwise it is redrawn to handle it. Without a suspense, false. *)
    let rec boundary_of region =
      match region.parent_region with
      | Some outer ->
          if outer.boundary && not region.in_fallback then Some outer else boundary_of outer
      | None -> None
    in
    (* Show error, and do not redraw until the suspense is recreated. *)
    let fail e =
      put (region.error e);
      if region.boundary then region.failed <- true
    in
    let throw thrown =
      match boundary_of region with
      | Some outer ->
          outer.thrown <- thrown :: outer.thrown;
          if not outer.drawing then schedule sw outer;
          true
      | None -> false
    in
    Eio.Fiber.fork ~sw (fun () ->
        Eio.Fiber.with_binding current_store region.store @@ fun () ->
        try
          Eio.Cancel.sub @@ fun cancel ->
          (cancel_draw := fun () -> Eio.Cancel.cancel cancel Redrawn);
          Fun.protect ~finally:(fun () ->
              finished := true;
              if not !stopped then (
                region.drawing <- false;
                release_transitions region))
          @@ fun () ->
          Eio.Switch.run @@ fun render_sw ->
          (* Draw render. The forked fiber starts at once and returns when it blocks. If all values are ready, it finishes without blocking.
             An awaited atom is turned into a function that waits for it and stored in waiting (passed on to the suspense). *)
          let attempt () =
            let waiting = Stdlib.ref None in
            let result, resolver = Eio.Promise.create () in
            Eio.Fiber.fork ~sw:render_sw (fun () ->
                Eio.Promise.resolve resolver
                  ( Eio.Fiber.with_binding reading () @@ fun () ->
                    match region.render () with
                    | node -> Ok node
                    (* If it is still computing, wait. The wait runs in the handler clause, so exceptions are returned to the get site with discontinue. *)
                    | effect Get read, k -> (
                        track read;
                        let state = state_of region.store read in
                        state.start ();
                        (match state.value with
                        | Some promise
                          when Option.is_none (Eio.Promise.peek promise) && !waiting = None ->
                            waiting :=
                              Some
                                (fun () -> try ignore (value_of region.store read) with _ -> ())
                        | _ -> ());
                        match value_of region.store read with
                        | value -> Effect.Deep.continue k value
                        | exception e -> Effect.Deep.discontinue k e)
                    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
                    | exception e -> Error e ));
            if Option.is_none (Eio.Promise.peek result) && not keep then
              if region.boundary then put ~fallback:true region.fallback
              else Option.iter (fun wait -> ignore (throw (Wait wait))) !waiting;
            (* On success draw the result; on failure pass the exception to error and draw that. *)
            match Eio.Promise.await result with
            (* Transition redraws and a suspense switching from fallback to content (reveal) are applied inside a view transition (as in React's ViewTransition). *)
            | Ok node ->
                if keep || region.showing_fallback then
                  let types =
                    List.concat_map
                      (fun (transition : transition) -> !(transition.types))
                      region.transitions
                  in
                  with_view_transition sw ~types (fun () -> put node)
                else put node
            | Error e -> if region.boundary || not (throw (Fail e)) then fail e
          in
          (* A suspense handles what inner regions such as memo passed to it. On an exception, show error; on a wait, show the fallback, wait, then redraw. *)
          let rec settle () =
            match region.thrown with
            | [] -> ()
            | thrown -> (
                region.thrown <- [];
                match List.find_map (function Fail e -> Some e | Wait _ -> None) thrown with
                | Some e -> fail e
                | None ->
                    put ~fallback:true region.fallback;
                    List.iter (function Wait wait -> wait () | Fail _ -> ()) thrown;
                    attempt ();
                    settle ())
          in
          attempt ();
          settle ();
          (* Drawing finished, so unsubscribe the previous draw (atoms read by this draw are already subscribed). A suspense stuck on error also unsubscribes this draw. *)
          if not !stopped then (
            List.iter (fun unsubscribe -> unsubscribe ()) region.held;
            region.held <- [];
            if region.failed then (
              List.iter (fun unsubscribe -> unsubscribe ()) !unsubscribes;
              unsubscribes := []))
        with
        | _ when !stopped -> ()
        | e when Eio.Switch.get_error sw = None ->
            Console.error [ Jstr.v ("exception while drawing: " ^ message_of e) ]))

(* Draws view into body, then runs f next. view reruns whenever an atom read with get changes, and only the diff is applied.
   next () waits for and returns the actions of events on elements with handlers, one at a time in event order. *)
let with_brr_dom sw store view f =
  let error e =
    let reason =
      match e with
      | Effect.Unhandled _ ->
          "performed an effect inside a view function (view functions run in another fiber, so the \
           ~handler of Uuu.run does not apply)"
      | _ -> "exception while drawing"
    in
    Console.error [ Jstr.v (reason ^ ": " ^ message_of e) ];
    Splice []
  in
  (* Place the markers at the end of body and draw between them (nodes already in body are kept). *)
  let first = marker () in
  let last = marker () in
  ignore (Jv.call (Brr.El.to_jv (Document.body G.document)) "append" [| first; last |]);
  draw sw
    {
      ns = html_ns;
      store;
      first;
      last;
      render = view;
      fallback = Splice [];
      error;
      boundary = false;
      children = [];
      stop = (fun () -> ());
      held = [];
      disposed = false;
      scheduled = false;
      memo = None;
      key = None;
      slot = "0";
      parent_region = None;
      drawing = false;
      drawn = false;
      urgent = false;
      thrown = [];
      version = 0;
      showing_fallback = false;
      hidden = None;
      failed = false;
      in_fallback = false;
      transitions = [];
    };
  f (fun () -> Eio.Stream.take actions)
