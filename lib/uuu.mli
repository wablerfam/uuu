(** An SPA library built on Eio and effects.

    - State lives in an {!atom} of the same shape as Jotai's, read with {!get_atom} and written with
      {!set_atom}. The app writes effects and their handlers in plain OCaml and passes the handler
      to {!run}
    - The screen is written as one expression in the same shape as htmlit ({!El}, {!At}). Event
      handlers are attached to elements with {!At.on}, using Brr's event types
    - When a value read with {!get_atom} inside a render function ([view] and the body of
      {!El.suspense}) changes, that render function runs again and only the difference from the
      previous tree goes into the DOM (unchanged elements are not recreated)
    - Startup is just {!run}. Where handlers are installed, fiber boundaries and cancellation are
      the library's job *)

(** {1 Atoms (same shape as Jotai)} *)

(** A type with no values. It is the write argument of a read atom, so {!set_atom} cannot be called
    on it *)
type nothing = |

type ('value, 'arg, 'result) atom
(** A container for state (Jotai's WritableAtom<Value, Args, Result>). {!get_atom} reads a ['value];
    {!set_atom} writes with an ['arg] and returns a ['result] *)

type 'a set_state_action = [ `Value of 'a | `Update of 'a -> 'a ]
(** What {!set_atom} takes for an atom that holds a value (Jotai's SetStateAction). [`Value v]
    replaces it with [v]; [`Update f] replaces the current value [old] with [f old] (Jotai's
    [set(atom, prev => next)]) *)

val atom : 'a -> ('a, 'a set_state_action, unit) atom
(** [atom init] is an atom that holds a value (Jotai's primitive atom). Replace it with
    [Uuu.set_atom count_atom (`Value 0)] or [Uuu.set_atom count_atom (`Update succ)]. An equal value
    (as with Jotai's [Object.is], strings and floats are compared by content, everything else with
    [==]) is not notified *)

val read_atom : (unit -> 'a) -> ('a, nothing, unit) atom
(** [read_atom read] is a read atom (Jotai's read-only atom). [read ()] is computed when it is read.
    If atoms read each other in a cycle (including reading itself), it raises [Failure] instead of
    waiting forever. [read] may perform effects and wait (Jotai's async atom). Reading it while it
    is computing waits; if [read] raises, the exception is raised where it was read.

    While a render function or a mounted atom subscribes to it (while it is mounted), each time an
    atom read with {!get_atom} inside it changes, the previous computation is stopped (Eio
    cancellation; a fetch given an abort signal is aborted too) and it is computed again. When it
    has no more subscribers (when it is unmounted), it unsubscribes from its dependencies, and a
    computation in progress goes on (as Jotai does not abort a pending promise on unmount; it is
    stopped only when it is computed again). Its value is kept, and when it is read again it is
    recomputed only if its dependencies changed (same as Jotai) *)

val write_atom : ('arg -> 'result) -> (unit, 'arg, 'result) atom
(** [write_atom write] is a write atom (Jotai's write-only atom). {!set_atom} calls [write arg] and
    returns its result (the return value of Jotai's write, such as the result of a save). Inside
    [write], read and write with {!get_atom} and {!set_atom}, and effects may be performed and
    waited on ({!set_atom} waits until the write finishes) *)

val read_write_atom : (unit -> 'a) -> ('arg -> 'result) -> ('a, 'arg, 'result) atom
(** [read_write_atom read write] is a read-write atom (Jotai's read-write atom). Reading works as in
    {!read_atom}, writing as in {!write_atom} *)

val unwrap : ('value, 'arg, 'result) atom -> ('value option, 'arg, 'result) atom
(** [unwrap atom] is an atom that reads [atom] without waiting (Jotai's [unwrap] without a fallback;
    [undefined] is [None]). While [atom] is computing it is [None], and it becomes [Some value] when
    the computation ends. If the computation raises, reading it raises the same exception (as in
    Jotai, errors are still thrown, so an {!El.suspense} shows its [error]). Reading it never waits,
    so no {!El.suspense} shows its [fallback] for it. Writing it writes [atom]. The same [atom]
    always gives the same unwrapped atom. A computation it is waiting for goes on when it is
    unmounted, and its value is kept for the next read (as Jotai keeps a pending promise when an
    atom is unmounted) *)

val atom_family :
  ('param -> ('value, 'arg, 'result) atom) ->
  ('param -> ('value, 'arg, 'result) atom) * ('param -> unit)
(** [let family, remove = atom_family make] is Jotai's [atomFamily]. [family param] is the atom
    [make param], made the first time and the same atom after that (an atom made again would be a
    new atom with its own state, so a suspense reading it would wait from the start each time).
    [remove param] forgets it ([family.remove(param)]), and the next [family param] makes a new one.
    Params are compared structurally ([=], with [Hashtbl]) instead of Jotai's [Object.is], so a
    tuple or record built again finds the same atom; params must not contain functions. Create it at
    the top level *)

(** {2 Atoms for specifications proved in Rocq}

    These match the definitions in [rocq/Uuu.v], installed with uuu (see {!El.indexed} too) *)

val step_atom :
  init:'state * 'job list ->
  step:('state -> 'cmd -> 'state * 'job list) ->
  perform:('job -> 'cmd) ->
  ('state, 'cmd, unit) atom
(** [step_atom ~init:(state, jobs) ~step ~perform] is an atom whose state starts at [state] and
    changes only by [step], the shape a specification extracted from Rocq has ([step] returns the
    next state and the jobs to do, such as fetching; [init] is the first state and the jobs to do
    first, like Elm's [init]). Reading it gives the state. The first time it is read in a store, it
    starts [jobs] in a fiber of their own, as an event handler's action (like a read atom that
    starts fetching when first read; unmounting does not stop them), run as below. If the store
    stops them (as {!with_store} does when it returns), the unfinished ones start again the next
    time it is read. [set_atom atom cmd] steps the state with [cmd] without waiting in between (so
    two clicks never both see the old state), then runs each job in order: [perform job] does it
    (with effects answered by the handler) and returns the command saying how it ended (turn
    expected failures into commands, and re-raise [Eio.Cancel.Cancelled]), and that command is
    stepped the same way (its jobs run before the next job). [set_atom] returns when every job has
    finished. So every state it holds is reachable from [state] by [step] ([reachable] in [Uuu.v]):
    an invariant proved for [init] and [step] holds for every state on the screen. The type of the
    atom only lets commands in, so there is no other way to change it. If [perform] raises (other
    than [Eio.Cancel.Cancelled]), [set_atom] raises it and the jobs left are not run: the state
    stays as the steps so far left it *)

val option_atom : (unit -> 'a option) -> ('a, nothing, unit) atom
(** [option_atom read] is a read atom of the value [read ()] returns, which waits while it is [None]
    (the nearest {!El.suspense} shows its [fallback]) and is recomputed when an atom read inside
    changes. While it waits it subscribes to [read] itself, so it ends even when nothing else has
    mounted the atoms [read] reads. Pass a query of the specification: with a spec that has
    [result : state -> int -> answer option],
    [option_atom (fun () -> Spec.result (get_atom spec_atom) i)] is shown by a suspense as the query
    says, so a [no_fallback_again] proved for the query ([Uuu.v]) holds on the screen. Make it once
    per argument ({!atom_family}) *)

val on_mount_atom : ('value, 'arg, 'result) atom -> (unit -> unit) -> unit
(** [on_mount_atom atom f] runs [f ()] in its own fiber only while [atom] is mounted (Jotai's
    onMount). It is stopped on unmount ([Eio.Cancel.Cancelled] is raised), so write cleanup with
    [Fun.protect] or similar. Inside [f], read and write with {!get_atom} and {!set_atom}, and
    effects may be performed *)

val get_atom : ('value, 'arg, 'result) atom -> 'value
(** [get_atom atom] reads the value of an atom. Call it inside a read atom's [read], a write atom's
    [write], an event handler ({!At.on} and so on), or a render function ([view] and the body of
    {!El.suspense}). When a value read inside [read] or a render function changes, it is recomputed
    and redrawn (as in Jotai, dependent atoms are recomputed once each in dependency order, so new
    and old values are never mixed in one computation. It may also be called inside a clause of
    {!run}'s [handler]). If the atom is still computing it waits (in a render function, the nearest
    {!El.suspense} shows its [fallback]); if it failed, it raises that exception *)

val start_transition : (unit -> unit) -> unit
(** [start_transition f] runs [f ()]; any {!El.suspense} redrawn by a {!set_atom} inside it keeps
    its previous content instead of switching to [fallback] while waiting for a value that is still
    computing (React's startTransition). On the first render, and when another update also redraws
    it, [fallback] is shown. Use it for things like refetching after a save *)

val transition : unit -> (bool, nothing, unit) atom * ((unit -> unit) -> unit)
(** [let pending_atom, start = transition ()] is React's useTransition
    ([const [isPending, startTransition] = useTransition()]). [start f] runs [f ()] in a transition,
    as {!start_transition} does, and [pending_atom] is [true] until [f] returns and the regions
    redrawn by {!set_atom} inside [f] finish rendering (including while [f] waits, as with React's
    async transitions). Setting it to [true] is an update outside the transition, so it renders
    right away while the previous content is kept (for example to show a loading label on a button).
    Create it at the top level *)

val add_transition_type : string -> unit
(** [add_transition_type name] adds a type to the current transition (inside the [f] of
    {!start_transition} or {!transition}) (React's addTransitionType). It is passed to the view
    transition of the redraw in that transition, so CSS [:active-view-transition-type(name)]
    applies, and it is also passed to the callbacks of {!El.view_transition}. Outside a transition
    it does nothing *)

val set_atom : ('value, 'arg, 'result) atom -> 'arg -> 'result
(** [set_atom atom arg] writes to an atom and returns the result of the write. For an atom that
    holds a value it replaces the value; for a write atom it calls [write arg] and waits until the
    write finishes. Call it inside an event handler, a [write], or {!on_mount_atom}. Calling it
    inside a render function or a read atom's [read] raises [Invalid_argument], since redrawing or
    recomputing would never stop.

    Event handlers, writes and {!on_mount_atom} actions each run in a fiber, and fibers switch only
    when one waits (as in Eio). So reading with {!get_atom} and then writing with [set_atom], with
    no wait in between, is never interleaved with another of them: nothing else writes between the
    read and the write. [get_atom] waits only on an atom that is still computing; effects answered
    by a handler and [Eio] operations may wait. A step function can therefore read a state, compute
    the next one and set it, and two clicks cannot both see the old state *)

val sub_atom : ('value, 'arg, 'result) atom -> (unit -> unit) -> unit -> unit
(** [sub_atom atom f] subscribes to [atom] in the current store and calls [f ()] each time its value
    changes (Jotai's store.sub). It returns a function that unsubscribes. The first subscription
    mounts the atom and removing the last one unmounts it. Use it in tests inside {!with_store} *)

(** {2 Store}

    An atom holds only its definition; values and in-progress computations are held by a store (same
    as Jotai). The same atom has a different value in a different store *)

type store
(** Where atom state is kept (Jotai's store) *)

val create_store : unit -> store
(** A new empty store (Jotai's createStore) *)

val default_store : store
(** The store used when none is given (Jotai's getDefaultStore) *)

val with_store : ?handler:((unit -> unit) -> unit) -> store -> (unit -> 'a) -> 'a
(** [with_store ~handler store f] runs [f ()] in [store] and returns its result. Inside [f], atoms
    can be read and written with {!get_atom}, {!set_atom} and {!sub_atom}, and read atoms are
    computed ([handler] is as in {!run}). Use it for tests that exercise atoms without a screen.
    Call it inside Eio ([Eio_brr.start] and so on). When [f] returns or raises, the fibers started
    inside it (such as {!on_mount_atom} handlers) are stopped, and in-progress computations and
    subscriptions are dropped (the same [store] can be used again) *)

(** {2 Tests}

    For tests inside {!with_store} that drive atoms the way the screen does, without timing *)

val spawn : (unit -> unit) -> unit -> unit
(** [spawn f] runs [f ()] in its own fiber in the current store, the same way an event handler
    attached with {!At.on} runs (the handler of {!with_store} is installed, and {!get_atom} reads
    without subscribing). [f] starts at once and [spawn] returns when [f] first waits (or finishes),
    without waiting for it to finish; it returns a function that stops it. An exception in [f] is
    only printed to the console *)

val settle : unit -> unit
(** [settle ()] waits until no fiber can run any more: every computation and action has finished or
    is waiting. Waiting on an [Eio.Promise] counts as waiting, so a fake API that holds its answer
    in a promise can be answered step by step. Fibers waiting on JavaScript (timers, fetch, ...) are
    not waited for *)

(** {1 The view tree (same shape as htmlit)} *)

(** Attributes *)
module At : sig
  type t
  (** An attribute. Same shape as htmlit's [At]; it goes into the DOM as HTML says *)

  type 'a cons = 'a -> t
  (** An attribute that takes a value *)

  val v : string -> string -> t
  (** [v name value] is the attribute [name="value"]. Apart from {!class'} and {!style}, don't write
      the same attribute twice *)

  val void : t
  (** Adds nothing *)

  val int : string -> int -> t
  (** [int name n] is [v name (string_of_int n)] *)

  val true' : string -> t
  (** [true' name] is the boolean attribute [name] ([v name ""]). For false, leave it out ({!if'})
  *)

  val if' : bool -> t -> t
  (** [if' cond at] is [at] if [cond] is true, {!void} if false *)

  val if_some : t option -> t
  (** [if_some o] is [at] if [o] is [Some at], {!void} if [None] *)

  (** {2 Common attributes} *)

  val accesskey : string cons
  val action : string cons
  val alt : string cons
  val autocomplete : string cons
  val autofocus : t
  val charset : string cons

  val checked : t
  (** Checked initially (the HTML checked attribute. It does not touch the current state after the
      user changes it) *)

  val class' : string cons
  (** Written more than once, the values are joined with spaces into one *)

  val cols : int cons
  val colspan : int cons
  val content : string cons
  val contenteditable : bool cons
  val datetime : string cons
  val defer : t
  val dir : string cons
  val disabled : t
  val download : string cons
  val draggable : bool cons
  val for' : string cons
  val height : int cons
  val hidden : t
  val href : string cons
  val id : string cons
  val lang : string cons
  val list : string cons
  val media : string cons
  val method' : string cons
  val name : string cons
  val placeholder : string cons
  val popover : string cons
  val popovertarget : string cons
  val popovertargetaction : string cons
  val rel : string cons
  val required : t
  val role : string cons
  val rows : int cons
  val rowspan : int cons

  val selected : t
  (** An option selected initially (the HTML selected attribute. It does not touch the current state
      after the user changes the selection) *)

  val spellcheck : string cons
  val src : string cons

  val style : string cons
  (** Written more than once, the values are joined with [;] into one *)

  val tabindex : int cons
  val title : string cons
  val type' : string cons

  val value : string cons
  (** The initial value of an input (the HTML value attribute). It does not touch the current value
      after the user types. Read submitted values with the form's [FormData] and so on, and clear
      them with [Brr_io.Form.reset] (both as HTML forms do) *)

  val width : int cons
  val wrap : string cons

  (** {2 Events}

      Each event's handler is called in its own fiber, so the next event is accepted even if the
      previous handler has not finished (as in Jotai, a handler does not wait for the one before).
      Inside a handler, read and write with {!get_atom} and {!set_atom}, and effects may be
      performed. An exception is only logged to the console and stops nothing else. Events in quick
      succession are all handled, in the order they happened, without dropping any.

      Which element's handler is called is as in the DOM. Each element listens with real listeners,
      so propagation and ordering with listeners outside uuu are exactly the DOM's. If one element
      has two or more handlers for the same event, all of them are called in the order written.

      Default actions (submitting a form navigates, clicking a link navigates, and so on) happen as
      HTML says. To prevent them or stop propagation, call Brr's [Ev.prevent_default] or
      [Ev.stop_propagation] in the part of {!on} that runs during dispatch
      ([At.on Brr_io.Form.Ev.submit (fun ev -> Brr.Ev.prevent_default ev; fun () -> ...)]) *)

  val on :
    ?capture:bool ->
    ?once:bool ->
    ?passive:bool ->
    'a Brr.Ev.type' ->
    ('a Brr.Ev.t -> unit -> unit) ->
    t
  (** [on type' f]: when the event [type'] ([Brr.Ev.dblclick] and so on) happens, [f] is called with
      the event, and the function it returns runs later in its own fiber. [f ev] is called during
      dispatch, so read things that can only be read during dispatch ([dataTransfer],
      [clipboardData], [currentTarget] and so on) there
      ([fun ev -> let files = ... in fun () -> ...]). Call [Uuu.get_atom] and [Uuu.set_atom] in the
      returned function. Writing [fun _ () -> ...] runs everything later.

      [capture], [once] and [passive] are addEventListener options (same as Brr's [Ev.listen_opts];
      all default to false). A [once] handler is removed by the browser after one call and is not
      reattached on redraw (removing the {!on} and adding it back calls it once more) *)

  (** {2 Elements}

      Get a rendered element with {!ref} and work with it as in the DOM, through Brr functions
      ([Brr.El.set_has_focus] and so on) or Jv *)

  val ref : (Brr.El.t -> unit -> unit) -> t
  (** [ref f] calls [f] with the element once it is in the DOM (children first, like React's ref),
      and calls the returned cleanup function when the element goes away or [f] changes
      ([At.ref (fun el -> Brr.El.set_has_focus true el; fun () -> ())]). On redraw, if [f] is the
      same function as before ([==]), it is not called again. While a suspense hides its content the
      cleanup is called, and [f] is called again when the content is shown (same as React). An
      inline function is a new function on every render, so the cleanup and [f] are called again on
      every render (same as React); use a top-level function for things that should be called once
  *)
end

(** Elements *)
module El : sig
  type html
  (** One node of the view tree. It can only be made with the functions below *)

  type cons = ?at:At.t list -> html list -> html
  (** An element with children *)

  type void_cons = ?at:At.t list -> unit -> html
  (** An element without children (an HTML void element) *)

  val v : ?at:At.t list -> string -> html list -> html
  (** [v ~at tag children] is the element [tag]. As in HTML parsing, elements inside [svg] and
      [math] are created in their namespaces, and inside [svg]'s [foreignObject] it goes back to
      HTML. Element names inside HTML are lowercased, [template] children go into its [content], and
      a [tr] written directly in a [table] is wrapped in a [tbody]. Attributes also follow HTML
      parsing: [xlink:], [xml:] and [xmlns] inside [svg] and [math] go into their namespaces, [type]
      is set first and [src] last. Attributes that cannot be set are logged to the console and
      skipped *)

  val txt : string -> html
  val txt_of : ('a -> string) -> 'a -> html
  val txtf : ('a, unit, string, html) format4 -> 'a

  val sp : html
  (** One space *)

  val nbsp : html
  (** One non-breaking space (U+00A0) *)

  val splice : ?sep:html -> html list -> html
  (** Lays out nodes without wrapping them. If [sep] is given, it goes between them *)

  val unsafe_raw : string -> html
  (** Parses an HTML string and inserts it as is. It is not escaped, so never insert strings from
      outside. It is recreated when the string changes. Inside [svg] and [math], it is parsed as if
      written there. As in HTML parsing ([innerHTML]), [script]s inside do not run *)

  val void : html
  (** Renders nothing *)

  (** {2 Elements (same as htmlit)} *)

  val a : cons
  val abbr : cons
  val address : cons
  val area : void_cons
  val article : cons
  val aside : cons
  val audio : cons
  val b : cons
  val bdi : cons
  val bdo : cons
  val blockquote : cons
  val br : void_cons
  val button : cons
  val canvas : cons
  val caption : cons
  val cite : cons
  val code : cons
  val col : void_cons
  val colgroup : cons
  val datalist : cons
  val dd : cons
  val del : cons
  val details : cons
  val dfn : cons
  val div : cons
  val dl : cons
  val dt : cons
  val em : cons
  val embed : void_cons
  val fieldset : cons
  val figcaption : cons
  val figure : cons
  val footer : cons
  val form : cons
  val h1 : cons
  val h2 : cons
  val h3 : cons
  val h4 : cons
  val h5 : cons
  val h6 : cons
  val header : cons
  val hgroup : cons
  val hr : void_cons
  val i : cons
  val iframe : cons
  val img : void_cons
  val input : void_cons
  val ins : cons
  val kbd : cons
  val label : cons
  val legend : cons
  val li : cons
  val link : void_cons
  val main : cons
  val map : cons
  val mark : cons
  val menu : cons
  val meta : void_cons
  val meter : cons
  val nav : cons
  val noscript : cons
  val object' : cons
  val ol : cons
  val optgroup : cons
  val option : cons
  val output : cons
  val p : cons
  val pre : cons
  val progress : cons
  val q : cons
  val rp : cons
  val rt : cons
  val ruby : cons
  val s : cons
  val samp : cons
  val script : cons
  val section : cons
  val select : cons
  val small : cons
  val source : void_cons
  val span : cons
  val strong : cons
  val style : cons
  val sub : cons
  val summary : cons
  val sup : cons
  val table : cons
  val tbody : cons
  val td : cons

  val textarea : cons
  (** The text inside is the initial value (as in HTML: [textarea [ txt text ]]). It does not touch
      the current value after the user types *)

  val tfoot : cons
  val th : cons
  val thead : cons
  val time : cons
  val title : cons
  val tr : cons
  val track : void_cons
  val u : cons
  val ul : cons
  val var : cons
  val video : cons
  val wbr : void_cons

  val key : string -> html -> html
  (** [key k html] adds a marker that pairs it, on redraw, with the node of the same key in the
      previous render (it does not appear in the DOM). On list items, reordering or removing items
      does not recreate the other items. When the order changes, nodes are moved so that as few as
      possible move. An element is kept only if the node of its key has the same tag and the same
      parent. It can be put on elements and on {!memo}; on text or a {!splice}, it goes on the
      region that wraps it *)

  val indexed : (int -> 'a -> html) -> 'a list -> html list
  (** [indexed render items] renders each item with [render i item] and gives row [i] the {!key}
      [string_of_int i]. Rows keyed by their position are what [kept] in [Uuu.v] is about: a proof
      that every row of the previous screen is still row [i] of the next one says that uuu keeps
      their elements (as long as each row keeps its tag) *)

  val memo : ?equal:('a -> 'a -> bool) -> ('a -> html) -> 'a -> html
  (** [memo render arg] is a region that renders [render arg]. When the outside is redrawn, it does
      not run again if [render] is the same as before ([==]) and [arg] is equal ([equal]; the
      default is a shallow comparison as in React's memo: records and tuples are compared field by
      field, like [Object.is]). Passing a tuple built on every render does not redraw if its
      contents are the same. Atoms read with {!get_atom} inside [render] are subscribed by this
      region only (when they change, only this region is redrawn). A function that captures outside
      values is a new function on every render, so it is redrawn instead of skipped (correctness is
      unaffected). To have it skipped, make [render] a top-level function *)

  val lazy' : (unit -> 'a -> html) -> 'a -> html
  (** [lazy' load] is a render function that, on its first render, loads the render function with
      [load ()] and renders it (React's lazy; [lazy] is an OCaml keyword, hence [lazy']). Like a
      read atom, [load] runs inside {!run}'s [handler], so it may perform effects to load. While
      loading, the nearest {!suspense} shows its [fallback]; on failure it goes to [error]. Once
      loaded, the store remembers it, and redraws do not load it again *)

  val view_transition :
    ?name:string ->
    ?default:string ->
    ?enter:string ->
    ?exit:string ->
    ?share:string ->
    ?update:string ->
    ?on_enter:(name:string -> types:string list -> unit -> unit) ->
    ?on_exit:(name:string -> types:string list -> unit -> unit) ->
    ?on_share:(name:string -> types:string list -> unit -> unit) ->
    ?on_update:(name:string -> types:string list -> unit -> unit) ->
    html ->
    html
  (** [view_transition ?name ?default ?enter ?exit ?share ?update ?on_enter ?on_exit ?on_share
       ?on_update node] puts a view transition on the elements of [node] (including elements inside
      keys and splices) (React's ViewTransition). Wrapping a region such as a {!suspense} puts it on
      the elements of both the content and the [fallback]. Only when redrawing for an update inside
      {!start_transition} or {!transition}, and when a {!suspense} switches from [fallback] to its
      content (reveal), are DOM changes applied inside [document.startViewTransition], animating the
      elements (other urgent updates do not animate). When an element that had a given [name] on the
      previous screen goes away and a new element with that [name] appears, the browser animates it
      as one element moving (from a card in a list to a detail view, for example), and its class is
      [share] (if two elements with the same [name] are shown at once, the browser skips the view
      transition). Wrapping a suspense and giving a [name] gives [fallback] and content the same
      name, so they switch as an [update] of one element (without it, [fallback] is [exit] and the
      content is [enter]). [name] is the [view-transition-name] (if absent, uuu assigns one per
      element; giving the same name to two elements makes the browser skip the view transition).
      [enter] (newly shown elements), [exit] (removed elements) and [update] (remaining elements)
      are the [view-transition-class], falling back to [default]. Both go into the element's style
      only during the view transition and are restored afterwards. The app writes the motion in CSS
      with [::view-transition-old(...)] and [::view-transition-new(...)]. If the browser has no view
      transitions, it just renders.

      A remaining element becomes [update] only when its content or its position or size changed
      (otherwise no class is set, same as React). [on_enter] and the others are per-case callbacks
      (React's onEnter and so on). When the browser starts the animation, they are called with the
      element's [view-transition-name] and the transition types ({!add_transition_type}), and the
      returned function is called when the animation ends (cleanup). The pseudo-elements are named
      [::view-transition-new(name)] and so on, and can be animated with Web Animations (the
      [pseudoElement] of [document.documentElement.animate]) or CSS. They are not called if the
      browser skips the view transition. To vary the motion by transition type, write it in CSS with
      [:active-view-transition-type(...)] *)

  val suspense : fallback:html -> error:(exn -> html) -> (unit -> html) -> html
  (** [suspense ~fallback ~error render] is a region that renders [render ()] (React's Suspense and
      ErrorBoundary in one). Each time a value read with {!get_atom} inside [render] changes, only
      this region is redrawn. While waiting for a value still computing inside it (including inside
      a {!memo}), it shows [fallback]. Content shown once is hidden, not discarded (display: none,
      same as React), and when the wait is over it comes back as it was, including half-typed
      values. When redrawing for an update inside {!start_transition}, the previous content stays
      shown while waiting. If [fallback] itself waits or raises, the outer suspense handles it.

      If an exception is raised inside, it is passed to [error] and rendered, and it stays in the
      error state until recreated (same as React's ErrorBoundary; to recover, recreate it with
      {!key}). A failure to fetch raises in the atom's computation, and [error] tells expected
      exceptions from unexpected ones *)
end

(** {1 Testing the view} *)

(** What {!render_tree} returns: elements, text, and each {!El.suspense} with what it shows. Splices
    and the other regions leave no trace, as in the DOM. A tree holds no functions, so trees can be
    compared with [=] (an [`Error] holds the exception, compared as exceptions are) *)
type tree =
  | Tree_element of {
      tag : string;
      key : string option;
          (** the key of {!El.key} on this element (on a region or splice, on its top elements) *)
      at : (string * string) list;
          (** the attributes (several [class] and [style] joined into one, as in the DOM) *)
      on : string list;  (** the names of the events listened to with {!At.on}, for {!fire} *)
      children : tree list;
    }
  | Tree_text of string
  | Tree_raw of string  (** HTML put with {!El.unsafe_raw}, as is *)
  | Tree_suspense of { shows : [ `Fallback | `Error of exn | `Content ]; children : tree list }
      (** an {!El.suspense}: whether it shows its [fallback] (its content waits), its [error] (with
          the exception its content raised) or its content, and the trees of what it shows. Unlike
          React's test renderer, it stays in the tree, so a test can compare what each suspense
          shows with a query of the specification ([no_fallback_again] in [Uuu.v]: [`Fallback] is
          [None]) *)

val render_tree : (unit -> El.html) -> tree list
(** [render_tree view] renders [view ()] in the current store without the DOM and returns what a
    first draw would show (like React's test renderer, [create(element).toJSON()], deprecated in
    React 19). Atoms are read as on the screen: an {!El.suspense} whose content waits on an atom
    still computing shows its [fallback], and one whose content raises shows its [error]
    ({!Tree_suspense} says which). Waiting outside any suspense waits until the value is there;
    raising outside any suspense raises. Each call renders afresh, so what only a redraw keeps (the
    previous content in a {!start_transition}, the error state of a suspense) is not reproduced. Use
    it inside {!with_store} (or uuu.stm) to check what the view shows for a state *)

val fire : ?event:Jv.t -> tree -> string -> unit
(** [fire tree name] dispatches the event [name] (["click"] and so on) to an element of the last
    {!render_tree}, as the browser would (like calling [props.onClick()] in React's test renderer):
    each handler attached with {!At.on} for [name] is called with the event, and the action it
    returns runs in its own fiber, as {!spawn} does. There is no DOM, so the event is [event], by
    default an object with [type] and [preventDefault] and [stopPropagation] that do nothing;
    handlers that read more from it (the target, a form) need an [event] that has it. As in the
    browser, a disabled form control ([button], [input], [select], [textarea], [option], [optgroup],
    [fieldset]), or one inside a disabled [fieldset], gets no event, so nothing happens. A handler
    added with [~once:true] is removed after it is called. An exception from a handler is logged
    with [console.error] and the other handlers still run; it is not raised by [fire]. The tree must
    come from the last {!render_tree} call (in any store). Raises [Invalid_argument] if the element
    does not listen to [name] *)

(** {1 Talking to the outside world}

    uuu does not wrap JS APIs. The app's handlers talk to the outside world through Brr and eio_brr.
    Handlers are written in plain OCaml and return a result with [continue] and a failure with
    [discontinue] to where it was performed
    ([| effect Find id, k -> (match find id with v -> Effect.Deep.continue k v | exception e ->
      Effect.Deep.discontinue k e)]). An [Eio.Cancel.Cancelled] raised when a computation or handler
    is stopped while waiting is returned the same way. Then the model's [try] can catch it and
    [Fun.protect]'s [finally] runs too (as in Algebraic Effects and Handlers), and if it escapes the
    model it becomes the atom's failure (or, when stopped, the stopped computation). Don't raise
    inside a clause without resuming [k], since that skips the model's [try] and [finally]. To abort
    a fetch when it is stopped, pass a [Brr.Abort] signal, as eio_brr does *)

(** {1 Startup} *)

val run :
  ?store:store -> ?handler:((unit -> unit) -> unit) -> view:(unit -> El.html) -> unit -> unit
(** [run ~store ~handler ~view ()] renders [view ()] into the body and reads and writes atoms in
    [store] (default {!default_store}). After that, each time an event happens, the handlers
    attached with {!At.on} and so on are called.

    [handler] is a function that nests the app's effect handlers
    ([fun f -> with_api_account @@ fun () -> f ()] and so on). Effect handlers do not cross fibers,
    so it is installed in each fiber of event handlers and read atom computations. It does not apply
    inside render functions, so don't perform effects in render functions. When waiting inside a
    handler clause, don't swallow [Eio.Cancel.Cancelled]; return it with [discontinue] (so that
    recomputation can stop it) *)
