# uuu

A single-page application library for OCaml 5. It builds on [Eio](https://github.com/ocaml-multicore/eio), effects, eio_brr and [Brr](https://erratique.ch/software/brr).

- **State** lives in atoms that follow [Jotai](https://jotai.org)'s core semantics.
- **Views** are plain OCaml expressions written in the shape of [htmlit](https://erratique.ch/software/htmlit).
- **Rendering** follows [React](https://react.dev): Suspense, transitions, memo and lazy.
- **Outside-world work** (fetching, timers, storage) is written by the app as ordinary OCaml effects and handlers. uuu only owns the frontend lifecycle: fibers, where handlers are installed, cancellation and redrawing.
- **Proofs** fit in: `step_atom` runs a specification proved in [Rocq](https://rocq-prover.org) and extracted to OCaml, `rocq/Uuu.v` states uuu's screen rules for the proofs, and `uuu.stm` checks the rest of the app against the specification with [qcheck-stm](https://github.com/ocaml-multicore/multicoretests), pressing the real buttons. See `examples/05_verified`, a shopping cart whose checkout is proved never to charge twice. `rocq/Net.v` and `uuu.net` carry the jobs of a specification between a client and a server over a network that loses and repeats messages, with what the app proves holding whatever the network does, and check the real code over a simulated one (`examples/06_net`).

```ocaml
let count_atom = Uuu.atom 0

let view () =
  let open Uuu in
  El.div
    [
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom count_atom (`Update pred)) ]
        [ El.txt "-1" ];
      El.txtf " %d " (Uuu.get_atom count_atom);
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom count_atom (`Update succ)) ]
        [ El.txt "+1" ];
    ]

let () = Uuu.run ~view ()
```

> Status: experimental (0.1.2). A hobby project, written largely with AI. The API is still moving, and it is not on opam.

## Acknowledgements and principles

uuu is a small layer that tries hard not to invent things. It borrows from:

- **Eio and eio_brr**: structured concurrency, fibers, cancellation and fiber-local bindings, running in the browser through js_of_ocaml (`--effects=cps`). Async atoms, Suspense, transitions and cancelled recomputation are all "a fiber waits, and later continues or is cancelled".
- **Brr**: every JavaScript API is used through Brr as is. uuu does not wrap `fetch`, events, forms or anything else. Events use Brr's typed `Ev.type'`. Forms are read with `Brr_io.Form.Data` and reset with `Brr_io.Form.reset`. `Ev.prevent_default` is called directly.
- **htmlit**: `El` and `At` have the same shape as htmlit, for example `El.div ~at:[ At.class' "x" ] [ El.txt "hi" ]`, `At.if'` and `El.splice`.
- **Jotai**: the atom model, store, `onMount`, read/write atoms, async atoms, `Object.is` comparison and topological recomputation.
- **React**: Suspense (merged with an error boundary), `startTransition`, `useTransition`, `<ViewTransition>`, `addTransitionType`, `memo`, `lazy`, keys and Fragments.

Design rules that follow from this:

- **Respect web standards.** uuu never changes the meaning of HTML or DOM APIs. Attributes are set as HTML attributes; `value` and `checked` are *initial* values, exactly as in HTML, and uuu never forces the live value back. The DOM is built so that it matches what the HTML parser would produce from the same markup:
  - tag names are lowercased in HTML;
  - `template` children go into `content`;
  - a `tbody` is implied for a bare `tr` inside a `table`;
  - svg and math elements and `xlink:` attributes get the right namespaces.
- **No global overrides.** uuu does not touch `Printexc`, and it adds no properties to DOM elements (listeners live in a `WeakMap`). Nodes that other scripts insert into a uuu-rendered area are left alone.
- **Follow the original APIs.** Atoms follow Jotai and rendering follows React. Anything neither library has is not added until a real example needs it.
- **Views are plain expressions.** There is no `dyn` or signal wrapper. A view is a function that is re-run, and its result is diffed.

## Installation

uuu is not on opam yet. Pin it from GitHub:

```sh
opam pin add uuu git+https://github.com/wablerfam/uuu.git
```

Then add `uuu` to the `libraries` of your executable and build it with `--effects=cps`:

```lisp
(executable
 (name main)
 (modes js)
 (js_of_ocaml (flags (:standard --effects=cps)))
 (libraries eio_brr uuu))
```

## Development

The repository uses a Nix dev shell with a project-local opam root. The shell also has Rocq, which `make build` uses to check the proofs of `examples/05_verified` and `examples/06_net`; without Rocq, those examples do not build (`spec.ml` is extracted from the proofs).

```sh
nix develop -c make setup         # once: create .opam/ and install dependencies
nix develop -c make perf          # performance tests (release build): atoms in node, rendering in headless Chrome
nix develop -c make build         # build the library and examples
nix develop -c make serve         # serve examples on http://localhost:8080/ (and the server of 06_net)
nix develop -c make test          # atom tests and the 05_verified and 06_net checks (js_of_ocaml + node)
nix develop -c make test-browser  # headless Chrome tests for the examples
nix develop -c make fmt           # ocamlformat
```

Examples (`examples/`):

| Example | Shows |
|---|---|
| `01_simple` | the smallest app: a primitive atom and click events |
| `02_react` | React features: a todo (forms through `FormData` and `Form.reset`, keyed lists, `El.memo`), tabs (`Uuu.transition` with `isPending`, `El.view_transition`, `El.suspense`, Fragments with `El.splice`), cards that open with a shared-element view transition, and transition types that pick the slide direction and settings (`El.lazy'`) |
| `03_react_jotai` | Jotai atoms in a notes app: primitive, derived, write-only and read-write atoms, async atoms, `on_mount_atom`, per-id atoms and refetching; `fieldset disabled` while saving |
| `04_effect` | effects and handlers: the same `Find_account` effect served by a fetch handler (abortable) or by a fake one (`?fake`); failures raised into `El.suspense` and recreated with `El.key` |
| `05_verified` | an app built on a proof: a shopping cart and checkout whose logic is specified and proved in Rocq (`Spec.v`: a cart is charged only by an accepted checkout, exactly once, cannot change while it is being paid, and orders are never lost, each staying the same row of the list; `make build` checks the proofs and extracts `spec.ml`), run by `Uuu.step_atom` (`shop.ml`), drawn by `shop_view.ml`, and checked against the specification by `Uuu_stm.Make_step`, which presses the buttons of the screen with a fake payment API (`test/`, run by `make test`) |
| `06_net` | a client and a server sharing their API over a faulty network: a guestbook whose `Rpc.v` has every job, its reply, what they look like as JSON and the server's `serve` (proved there: whatever the network delivers, each posted note is kept once, in the order they first came), and whose `Spec.v` has the client's `step` (it shows the notes the server had). Both are extracted to `spec.ml`: the server runs `Net.answer`, the client `Net.ask` and `Net.reply_to`, sending with `Uuu_net_fetch.call` from its handler (an outbox in localStorage sends again what a closed page left), and `serve.ml` (cohttp-eio) answers with `Guestbook_server.handle`. `test/` runs the real atom and server over `Uuu_net.Sim`, a network that loses, repeats and reorders requests and stops the client, and checks what the two files prove, and checks a server written by hand against `Rpc.v` over it |

## Guide

### Atoms

```ocaml
let count_atom = Uuu.atom 0                                  (* primitive atom *)
let double_atom = Uuu.read_atom (fun () -> Uuu.get_atom count_atom * 2)   (* derived *)
let reset_atom = Uuu.write_atom (fun () -> Uuu.set_atom count_atom (`Value 0))  (* write-only *)

Uuu.set_atom count_atom (`Update succ)    (* Jotai: set(countAtom, c => c + 1) *)
Uuu.set_atom count_atom (`Value 10)       (* Jotai: set(countAtom, 10) *)
Uuu.set_atom reset_atom ()
```

- The atom type is `('value, 'arg, 'result) atom`, like Jotai's `WritableAtom<Value, Args, Result>`. `set_atom` returns the result of `write`, and it waits until `write` has finished.
- A primitive atom takes a `'a set_state_action`, which is either `` `Value v `` or `` `Update f ``.
- Read-only atoms have `'arg = nothing`, an empty type, so calling `set_atom` on one is a type error.
- Values are compared like `Object.is`: strings and floats by content, everything else with `==`. Setting an equal value does not notify subscribers.
- A read atom is computed when it is read. While it is mounted, which means something subscribes to it, it recomputes when any atom it read changes. A previous computation still running at that point is cancelled. Dependents recompute in topological order, so a diamond never mixes an old value with a new one.
- When a read atom is unmounted, a computation still running goes on, as Jotai does not abort a pending promise on unmount. If it is read while unmounted, it recomputes only if a dependency changed.
- `on_mount_atom atom f` runs `f` in a fiber while `atom` is mounted. On unmount the fiber is cancelled, so write cleanup with `Fun.protect`.
- Atoms are only definitions; their state lives in a `store`. Use `create_store`, `default_store`, `run ~store`, and `with_store store f` for tests without a screen.
- Inside `with_store`, `sub_atom atom f` is Jotai's `store.sub`.
- Inside `with_store`, `spawn f` runs `f` in its own fiber the way a click runs an event handler, and `settle ()` waits until no fiber can run (every computation and action has finished or waits on something, such as an `Eio.Promise`), so tests can drive atoms step by step without timing.
- Inside `with_store`, `render_tree view` renders the view without the DOM and returns what a first draw shows, like React's test renderer: a suspense whose content waits shows its `fallback`, and one whose content raises shows its `error`. Unlike React's, each suspense stays in the tree as `Tree_suspense` with what it shows (`` `Fallback ``, `` `Error e `` or `` `Content ``), so a test can compare it with a query of the specification. Elements carry their `El.key` and the names of the events they listen to, and `fire tree "click"` dispatches an event to one, running its handler as a click would. Tests can check what the screen shows for a state, and drive the app through its buttons.
- `unwrap atom` is Jotai's `unwrap` (without a fallback): an atom that never waits, `None` while `atom` is computing, then `Some v`. A failure is still raised where it is read, and writing it writes `atom`. A computation it waits for goes on after it is unmounted, as Jotai keeps a pending promise. Tests can read whether an atom is still waiting. (Jotai v3 removed `loadable`; catch the exception to get one.)
- `step_atom ~init:(state, jobs) ~step ~perform` runs a step function `state -> cmd -> state * job list`, the shape a Rocq specification extracts to. Reading it gives the state, and the first read in a store starts `jobs`, the jobs to do first (like Elm's `init`); setting a command steps it, then does each job with `perform` (which returns the command saying how the job ended) and steps that too. The state changes only by `step`. See [Proofs](#proofs-and-model-based-tests-uuustm).
- `option_atom read` waits while `read ()` is `None` and is its value once it is `Some`, so a suspense shows what a query of the specification says.
- `let family, remove = atom_family make` is Jotai's `atomFamily`: `family param` makes `make param` once and returns the same atom after that, and `remove param` forgets it. Params are compared structurally, not with `Object.is`.
- Fibers switch only when one waits. Reading with `get_atom` and then writing with `set_atom`, with no wait in between, is never interleaved with another event handler, so a step function can read a state and set the next one without two clicks both seeing the old state.
- Calling `set_atom` inside a view or a read atom raises `Invalid_argument`. Atoms that read each other in a cycle fail with `Failure`.

Apart from `unwrap`, `atom_family` and the atoms for specifications (`step_atom`, `option_atom`), there are no utils such as `atomWithRefresh`. Write them with plain OCaml:

```ocaml
(* atomWithRefresh: read a counter atom, and bump it to refetch *)
let refresh_atom = Uuu.atom 0
let notes_atom = Uuu.read_atom (fun () -> ignore (Uuu.get_atom refresh_atom); Effect.perform List_notes)
```

### Async atoms, effects and handlers

A read atom becomes async when it performs an effect and waits; readers simply call `get_atom`, which is Jotai's `await get(a)`. The app defines the effects, and a handler gives them meaning:

```ocaml
exception Api_error of string
type _ Effect.t += Find_account : int -> Account.t Effect.t

let with_api_account f =
  match f () with
  | result -> result
  | effect Find_account id, k -> (
      let abort = Brr.Abort.controller () in
      let init = Brr_io.Fetch.Request.init ~signal:(Brr.Abort.signal abort) () in
      match
        let response = Eio_brr_io.Fetch.url ~abort ~init (Jstr.v (Printf.sprintf "account%d.txt" id)) in
        if not (Brr_io.Fetch.Response.ok response) then raise (Api_error "not found");
        (* ... *) account
      with
      | account -> Effect.Deep.continue k account
      | exception e -> Effect.Deep.discontinue k e)

let () = Uuu.run ~handler:(fun f -> with_api_account @@ fun () -> f ()) ~view ()
```

- Handler clauses are plain OCaml. Results go back with `Effect.Deep.continue k`, failures with `Effect.Deep.discontinue k e`, so the exception is raised where the effect was performed, as algebraic effects and handlers intend.
- The model can then catch it with `try`, and its `Fun.protect ~finally` runs. If it escapes the model, the atom's computation fails and the exception reaches `El.suspense`'s `error`.
- Cancellation is a failure too: if the computation is cancelled while the clause is waiting, `Eio.Cancel.Cancelled` is discontinued into the model, its cleanups run, and uuu drops that computation.
- Do not raise out of a clause without resuming `k`. The exception would skip the model's `try` and `finally`.
- Handlers are installed per fiber, for every event handler and every atom computation. They do not apply inside view functions, so views must not perform effects.
- `get_atom` works inside handler clauses as well. In a computation, what it reads becomes a dependency.

### Views

```ocaml
El.ul
  (List.map (fun todo -> El.key (string_of_int todo.id) (El.memo todo_view todo)) todos)
```

- `El`, `At`, `El.splice` (React's Fragment), `El.unsafe_raw` and `At.if'` work as in htmlit.
- `El.key k node` pairs a node with the previous render, React's `key`. A key on text or a splice wraps it in its own region. `El.indexed render items` keys row `i` with `i`, for lists whose rows keep their position.
- Keyed children are moved with a longest-increasing-subsequence pass, so the fewest DOM nodes move. Moves use `moveBefore` where the browser has it, so focus, iframes and playing media survive a reorder.
- The view and the inside of every `El.suspense`, `El.memo` and `El.lazy'` are *regions*. A region re-runs when an atom it read changes, and only its diff reaches the DOM.

### Events

```ocaml
At.on Brr.Ev.click (fun _ () -> Uuu.set_atom count_atom (`Update succ))

At.on Brr_io.Form.Ev.submit (fun ev ->
    Brr.Ev.prevent_default ev;                       (* runs while the event is dispatched *)
    let form = Brr_io.Form.of_el (Brr.El.of_jv (Brr.Ev.target_to_jv (Brr.Ev.current_target ev))) in
    let title = (* read Brr_io.Form.Data.of_form form *) "..." in
    Brr_io.Form.reset form;
    fun () -> Uuu.set_atom add_todo_atom title)    (* runs later in its own fiber *)
```

The handler has two stages.

- **`f ev` runs synchronously during dispatch.** This is where to call `prevent_default` and `stop_propagation`, and to read `dataTransfer`, `clipboardData`, `currentTarget` or form data.
- **The returned function runs later in a fiber.** There it can `get_atom`, `set_atom`, perform effects and wait.

Events are queued in order and never dropped, and handlers run concurrently. Each element gets real listeners, so bubbling and the ordering with non-uuu listeners are exactly the DOM's. Several handlers for the same event on one element all run.

`At.on ?capture ?once ?passive` passes the addEventListener options through, as Brr's `Ev.listen_opts` does.

### Refs

```ocaml
let focus_ref el = Brr.El.set_has_focus true el; fun () -> ()

El.input ~at:[ At.ref focus_ref ] ()
```

`At.ref f` calls `f el` once the element is in the document, children first, like React's ref callback. The returned cleanup runs when the element goes away or `f` changes. An inline function is a new function on every render, so it is detached and called again each time, as in React; use a top-level function to call it once. While a suspense hides its content, the refs inside are cleaned up, and they are called again once the content is shown, as in React.

### Suspense, errors and transitions

```ocaml
El.suspense
  ~fallback:(El.p [ El.txt "loading" ])
  ~error:(function Api_error m -> El.p [ El.txt m ] | e -> El.p [ El.txt (Printexc.to_string e) ])
  (fun () -> let account = Uuu.get_atom account_atom in El.p [ El.txt account.name ])
```

- While anything inside it waits, including inside `El.memo`, a suspense shows `fallback`. Content it already revealed is hidden with `display: none`, not destroyed, so typed input and scroll position survive. When the wait ends, it is shown again.
- An exception inside a suspense is rendered with `error`, and the suspense stays in the error state until it is recreated, as with React's ErrorBoundary. To retry, recreate it with `El.key`.
- Expected failures that the user fixes on the spot, such as a rejected save, are returned as values. Failures to load raise.
- Waiting or errors inside `fallback` itself go to the outer suspense.
- `Uuu.start_transition (fun () -> Uuu.set_atom ...)` is React's `startTransition`. Regions redrawn only by updates inside a transition wait until nothing they read is pending, and then commit together. Already-revealed suspense boundaries keep their content instead of showing `fallback`, and the parts outside them do not update early.
- Urgent updates still show fallbacks, and new boundaries still show their fallback.
- `let pending_atom, start = Uuu.transition ()` is React's `useTransition`. `start f` runs `f` as a transition, and `pending_atom` stays `true` until `f` returns and every region it redraws has been drawn, including while `f` waits, as in React 19's async transitions. Setting it is an urgent update, so a "loading" hint shows at once while the old content stays.

### View transitions

```ocaml
El.view_transition ~default:"tab-content" (El.div [ content ])
```

```css
::view-transition-old(.tab-content) { animation: 150ms ease-out both fade-out; }
::view-transition-new(.tab-content) { animation: 150ms ease-in both fade-in; }
```

- `El.view_transition ?name ?default ?enter ?exit ?share ?update ?on_enter ?on_exit ?on_share ?on_update node` is React's `<ViewTransition>`, built on the browser's `document.startViewTransition`.
- Only redraws from `start_transition` and `Uuu.transition`, and suspense reveals (a boundary replacing its `fallback` with content), animate. Other urgent updates draw as usual.
- Shared elements: when an element named `name` leaves and a new one with the same `name` appears (a card in a list opening into a detail view), the browser morphs one into the other, and the new one gets the `share` class. Two elements with the same name on screen at once make the browser skip the transition.
- Wrapping a suspense (or a memo) applies to the top elements of both its content and its `fallback`. With a `name`, fallback and content share it and cross-fade as one `update`; without one, the fallback exits and the content enters.
- During the transition, the elements get `view-transition-name` (`name`, or one generated per element) and `view-transition-class`: `exit` for the old snapshot, then `enter` for new elements and `update` for kept ones whose content or position changed (unchanged ones get no class), falling back to `default`. Their inline style is restored afterwards.
- `Uuu.add_transition_type name` is React's `addTransitionType`: inside a transition it adds a type, which is passed to `startViewTransition`, so CSS can match `:active-view-transition-type(name)`. Use that selector for per-type animations instead of React's per-type class objects.
- `on_enter`, `on_exit`, `on_share` and `on_update` are React's `onEnter` and friends. Once the browser starts animating, each is called with the element's `view-transition-name` and the transition types, and the function it returns runs when the animation finishes. Animate the pseudo-elements (`::view-transition-new(name)`, ...) with Web Animations or CSS. Skipped transitions call nothing.
- Animations are plain CSS on `::view-transition-old` / `::view-transition-new`. Without view transition support, the update is drawn directly.

### memo and lazy

- `El.memo ?equal render arg` skips re-rendering while `render` is the same function (`==`) and `arg` is equal. The default `equal` is React's shallow comparison: record and tuple fields are compared like `Object.is`.
- Atoms read inside a memo are subscribed there, so only the memo redraws.
- A memo is not a boundary. Waits and errors go to the nearest suspense.
- `El.lazy' load` is React's `lazy`. The first render runs `load ()` inside a read atom, so handlers apply and the nearest suspense waits. The loaded view function is then remembered by the store. `lazy` is an OCaml keyword, hence the prime.

### Proofs and model-based tests (uuu.stm)

uuu keeps the logic of an app apart from the outside world: atoms hold plain values, read and write atoms are plain functions, and fetching and timers are effects answered by a handler. So the logic can be a pure function proved in Rocq, and the rest can be checked against it. `examples/05_verified`, a shopping cart with a checkout, is built this way, in three layers:

1. **Rocq proves the specification.** `Spec.v` has the state of the shop and `step : state -> cmd -> state * job list`, which returns the next state and the jobs to do (here `Charge items`). It proves that only an accepted checkout charges, exactly the cart shown, once; that the cart cannot change while it is being paid; that an empty cart is never charged; that paying never starts with an empty cart in any state the app can reach; that a payment that succeeds records the cart that was paid; that a declined payment keeps the cart; and that each order stays the same row of the list. `make build` checks the proofs and extracts `spec.ml`.
2. **The app runs the proved code.** `shop.ml` is one line of state, `Uuu.step_atom ~init:(Spec.init, []) ~step:Spec.step ~perform`, and `perform`, which does a job: it performs `Charge` and turns how the payment ended into `Paid` or `Declined`. The view sets commands on the atom and asks the specification whether a button can be pressed.
3. **qcheck-stm checks the rest.** `Uuu_stm.Make_step` presses the buttons of the real view (`render_tree`, `fire`) with a fake payment API whose replies come one at a time, sometimes the same button twice on the same screen, as a double click before it is drawn again. Its model is `Spec.step` itself, so there is no hand-written model: after every command, the atom must be what `Spec.step` says, the payments waiting for a reply must be exactly the jobs `Spec.step` returned, and every button must be disabled exactly when the specification says. A failure shrinks to a short sequence of commands, such as `Add Coffee; Add Bagel; Checkout` showing a cart charged with its items in another order.

`rocq/Uuu.v`, installed with uuu, states what the proofs rely on from uuu, so a specification can be proved in its terms:

| `Uuu.v` | uuu |
|---|---|
| `reachable init step`, `invariant`: an invariant that `init` has and `step` keeps holds in every state | `Uuu.step_atom ~init:(init, jobs) ~step ~perform` changes its state only by `step` |
| `kept grows old new`: every row of `old` is still the same row of `new` (`kept_refl`, `kept_app`, `kept_last`) | `El.indexed` keys row `i` with `i`, and `El.key` keeps the element of a key while its tag and parent stay the same |
| `no_fallback_again inv next show`: a suspense showing a value never falls back | `Uuu.option_atom` waits while a query is `None`, and `El.suspense` shows its fallback while waiting |

It also has the list lemmas Corelib lacks. A spec copies it next to itself with `%{lib:uuu:rocq/Uuu.v}` and requires it. That uuu draws by these rules is checked by uuu's tests, not proved.

The test of 05 is the specification's functions plus how the user and the payment API act:

```ocaml
module Shop_test = struct
  type state = Shop.state
  type cmd = Shop.cmd
  type job = Shop.job
  type reply = Approve of string | Decline of string | Crash
  type view = (string * bool) list (* each button's label, and whether it is disabled *)

  let state () = Uuu.get_atom Shop.shop_atom
  let init = (Spec.init, [])
  let step = Spec.step

  (* What Shop.perform should turn a reply into *)
  let answer _ = function Approve receipt -> Spec.Paid receipt | Decline m -> Declined (Shop.Card_declined m) | ...

  (* The fake payment API: a charge waits for its reply *)
  let handler reply f =
    match f () with
    | () -> ()
    | effect Shop.Charge items, k -> (match reply (Spec.Charge items) with Approve r -> Effect.Deep.continue k r | ...)

  let run cmds = (* draw Uuu.render_tree Shop_view.view once, and Uuu.fire the button of each cmd *)
  let view () = (* the buttons of Uuu.render_tree Shop_view.view *)
  let expected_view shop = (* add and remove are disabled while paying, pay when not Spec.can_checkout *)
  (* arb_cmd, arb_reply, precond, show_state, show_cmd, show_job, show_view *)
end

module Test = Uuu_stm.Make_step (Shop_test)
(* Test.agree_test ~sw ~count:500 ~name:"shop" is a QCheck test *)
```

For atoms not made with `step_atom`, `Uuu_stm.Make` takes a hand-written model (`next_state`) and an `observe` that reads the atoms. `uuu.stm` is built when qcheck-stm is installed. For each generated sequence of commands it runs the atoms in a store of their own (`with_store`), runs each command as an event handler does (`spawn`), and settles before comparing.

### An API in Rocq, over a faulty network (uuu.net)

An app's API is a Rocq file, `Rpc.v`, in place of an OpenAPI document: every job, its reply, what they look like as JSON, and what the server does, with what it is proved to do. RPC libraries share the types of a call; here the client and the server share the API's behaviour, proved over a network that may lose a message, deliver it again later, or deliver it after newer ones, and run as extracted code.

`rocq/Net.v`, installed with uuu (it needs Rocq's standard library, `rocq-stdlib`), has each client number its jobs and put each in an envelope with its name and number, sending it until the reply comes back and only then the next. The server keeps, for each client, the number of the last job it served and its reply: it answers that one again without serving it, and an older one with no reply (`receive`, for any `serve`). It proves that whatever the network delivers, each job is served at most once, and, as each client sends one job at a time, that the server's state is that of serving the first delivery of each envelope once, in the order they first came (`each_once`), so the server need not be idempotent. It keeps one reply per client, not one per job (`one_each_run`). A browser does send one job at a time: modelled as one that keeps the envelopes not yet answered in an outbox, across its pages, and sends only the oldest, it is proved that whatever the network does and however often the page is reloaded, what the server gets is in order (`in_order_go`, `served_once`), and as the schemas read back what they write (`Roundtrip`, `derive_roundtrip`), so is the JSON it sends (`envelopes_asks`; in 06, `browser_posted_once`); `Uuu_net.call` sends so, running the model's outbox (`push`, `oldest`, `pop`), extracted to `lib/net/net_outbox.ml` (kept in the repository, so uuu.net builds without Rocq). It also has JSON and its schemas, found by type (`Json`), the envelopes `{"client": ..., "seq": ..., "job": ...}` and `{"client": ..., "seq": ..., "reply": ...}`, and the server's `answer` that reads one and writes the other. The schema of an app's type is derived from its definition (`derive_json`, in Ltac2), so as JSON a type is what `Rpc.v` says it is: a type with one constructor is an object of its arguments by their names, and one with more a variant, a constructor without arguments by its name and one with arguments as an object of its name and its arguments (a single argument without a name, as in `Account : account -> reply`, is written as itself). A constructor or a field may be given another name, as in `ltac2:(derive_json Weather_block as "weather")`; a name that is not one of them is an error, and two of the same make `derive_roundtrip` fail. A named argument of type `option T` may be left out: `None` is not written, and one left out or `null` is read as `None`, so a field can be added without breaking older servers. A float is read from an integer too (`12`, as JavaScript writes `12.0`). A call is a job and what its reply says (`call job reply A`, a pair), and `answers serve k` that the server's reply to it says that, whatever its state, so the client gets it (`reply_of_answers`). A job the app says only reads (`reads`, proved with `only_reads`) is sent as a query, `{"query": ...}` and `{"reply": ...}`, without a number and any number at a time, once the envelopes left in the outbox are answered: the server serves it and keeps nothing (`answer_query`), so what holds of the envelopes holds with queries among them:

```coq
Require Import Net.

(* "Load", or {"Send": {"note": "hello"}} *)
Inductive job := Load | Send (note : PrimString.string).

#[export] Instance job_json : Json job := ltac2:(derive_json).

(* It reads back what it writes, so the server reads the job the client sends (read_ask) *)
#[export] Instance job_roundtrip : Roundtrip job.
Proof. derive_roundtrip. Qed.

(* {"no": 1, "note": "hello"} *)
Record entry := { no : nat; note : PrimString.string }.

#[export] Instance entry_json : Json entry := ltac2:(derive_json).

(* Load, and the notes of its reply *)
Definition load : call job reply (list entry) := (Load, Some).

Theorem load_answers : answers serve load.
Proof. intros s; discriminate. Qed.

(* Whatever the server is sent, in whatever order and however often, it keeps the note of each envelope once, as each
   client sends one job at a time *)
Theorem posted_once : forall store vs,
  in_order PrimString.eqb nil (envelopes (J := job) vs) = true ->
  state (answer_all serve reads (start store) vs) =
  store ++ numbered (length store) (sent (firsts PrimString.eqb nil (envelopes (J := job) vs))).
```

Text is Rocq's primitive string, extracted as an OCaml string. `uuu.net` (for the browser and a native server) turns the extracted JSON into text, and has the client's `call` (sending a call's job until the reply comes, and giving what the call says of it, with an outbox for what a closed page left: `uuu.net.fetch` keeps it in localStorage; with `~tries`, it gives up on a server it cannot reach, leaving the envelopes there for the next call). It fails with `Refused` (a 4xx: the job was not done), `Wrong_reply` (a 2xx that is not the call's reply: it may have been), `Server_error` (a 5xx but 502, 503 and 504, 5 times: the server failed on it, so it is taken out of the outbox rather than stop the ones after it; it may have been done, or, if a closed page left it, be done later, after newer ones: of what the server gets only `once` holds then, not `each_once`) or `Unreachable` (given up: it may yet be). A request without a response in 10 s is taken as lost. An envelope a closed page left that is taken out without its reply (as when a new version of the API refuses those of the old) is told to the outbox's `drop`: `Uuu_net_fetch.dropped` gives them, the server's `answer` (to run the extracted `Net.answer`), and `Sim`, a simulated network that loses, repeats and reorders requests, delivers other clients' requests and stops the client while it sends, all decided by a seed. The client asks through an effect of its own, so a handler decides how a call travels: by fetch in the browser, or over `Sim` in a test, which runs the real atom and server and checks what the specification proves:

```ocaml
let net =
  Uuu_net.make ~ask:Spec.rpc_ask ~reply_to:Spec.rpc_reply_to ~query:Spec.rpc_query
    ~queried:Spec.rpc_queried

let handler f =
  match f () with
  | () -> ()
  | effect Call call, k ->
      Effect.Deep.continue k
        (Uuu_net.call net ~id:{ client; seq = next () } ~send:(Uuu_net.Sim.send sim) ~wait:ignore
           ~outbox call)

(* After the client's posts: Rpc.posted_once of the real server *)
Spec.in_order String.equal [] envelopes && store = Spec.numbered 0 (Spec.sent (Spec.firsts String.equal [] envelopes))
```

What is assumed and not proved: the server keeps its state and each client's last reply together, and they last (a server that forgets them when it restarts serves a job sent again a second time); a client's name is known only to it (there is no authentication); the model of the clients is one browser, whose pages come one after another (pages open at once share the outbox without a lock, and other browsers are not proved); the last replies are kept forever, one for each page opened; a 4xx comes from the server (so the envelope was delivered); and a client waits as long as the server cannot be reached, unless it is told to give up (then the job may still be done, when its next call sends the envelope).

A server that cannot run the extracted code (in another language, or over a database) is checked against `Rpc.v` the same way: over `Sim`, each request goes to it and to the extracted server, and `Uuu_net.agree` tells whether the two responses say the same.

## Compatibility

### Jotai

| Jotai | uuu |
|---|---|
| `atom(init)` | `Uuu.atom init` |
| `atom(read)` | `Uuu.read_atom read` |
| `atom(null, write)` | `Uuu.write_atom write` |
| `atom(read, write)` | `Uuu.read_write_atom read write` |
| `get` in read/write | `Uuu.get_atom` (an effect) |
| `set` in write, `store.set` | `Uuu.set_atom` (returns write's result) |
| `set(a, prev => next)` | `` Uuu.set_atom a (`Update f) `` |
| async atom, `await get(a)` | perform an effect and wait in `read`; `get_atom` waits |
| `signal` (abort) | Eio cancellation |
| `atom.onMount` | `Uuu.on_mount_atom` (a fiber; cleanup with `Fun.protect`) |
| `createStore`, `getDefaultStore` | `Uuu.create_store`, `Uuu.default_store` |
| `store.get` / `set` / `sub` | `get_atom` / `set_atom` / `sub_atom` inside `Uuu.with_store` |
| `Object.is` equality | the same: strings and floats by content, others `==` |
| `Provider` | none; pass `~store` to `Uuu.run` |
| `unwrap` (`jotai/utils`) | `Uuu.unwrap` (no fallback) |
| `atomFamily` (`jotai-family`) | `let family, remove = Uuu.atom_family make` |
| other `jotai/utils` | not provided; see the guide for plain-OCaml versions |

Differences:
- `set_atom` always waits for `write` to finish, like `await set(...)`.
- Calling `set_atom` on a read-only atom is a type error, not a runtime error.
- `onMount` is a fiber, not a function that receives a setter and returns a cleanup.

### React

| React | uuu |
|---|---|
| JSX / elements | `El` / `At` (htmlit) |
| Fragment, `<Fragment key>` | `El.splice`, `El.key k (El.splice ...)` |
| `key` | `El.key` |
| `onClick` etc. | `At.on Brr.Ev.click (fun ev -> ... fun () -> ...)` |
| `onClickCapture` | `At.on ~capture:true Brr.Ev.click ...` |
| `ref` callback (with cleanup) | `At.ref (fun el -> ... fun () -> ...)` |
| `memo(Component, arePropsEqual)` | `El.memo ?equal render arg` (default shallow equality) |
| `<Suspense fallback>` + ErrorBoundary | `El.suspense ~fallback ~error` |
| `startTransition` | `Uuu.start_transition` |
| `useTransition` (`[isPending, startTransition]`) | `let pending_atom, start = Uuu.transition ()` |
| `lazy` | `El.lazy'` |
| `<ViewTransition>` | `El.view_transition` |
| `react-test-renderer` (`create(element).toJSON()`, deprecated in React 19) | `Uuu.render_tree view` inside `Uuu.with_store` |
| `props.onClick()` on a test renderer element | `Uuu.fire tree "click"` |
| `addTransitionType` | `Uuu.add_transition_type` |

Differences:
- Suspense and the error boundary are a single construct.
- Atoms hold one value, so an urgent redraw during a transition already sees the new state. A region that reads both `pending_atom` and the changed atom (the tab buttons, say) updates at once, while the regions waiting for the transition keep their old content. React would render the urgent pass with the old state.
- Updates after a wait inside `start_transition` stay in the transition. React 19 would need them wrapped again.
- `lazy` does not split code; `load` is whatever the app's handler does.
- `El.view_transition` takes class names as strings; per-type classes are written in CSS with `:active-view-transition-type()`. Callbacks get the view transition name instead of React's instance object, since Brr has no Web Animations binding.
- There are no Fragment refs. Reach the elements with `At.ref` on each.
- There are no components, hooks or local component state. State lives in atoms, and memo, suspense and lazy are view functions.

## Architecture

All of this lives in `lib/`, about 2,500 lines. The public surface is `lib/uuu.mli`; the other modules are internal to the library.

### Atoms and stores

- **Definitions and state.** An atom is a definition: an `id`, a `make` that creates its per-store state, a `write`, and an optional `on_mount`. A store maps atom ids to state. That state holds a result promise, a version, the number of waiters, the subscribers, and `start`, `mount`, `unmount` and `abandon`.
- **Current store.** The current store is a fiber-local binding (`Eio.Fiber.with_binding`). Event handlers, computations and draws all inherit it.
- **Reading.** `get_atom` is the effect `Get`. Computations, draws and event fibers handle it.
  - Computations and draws subscribe to what they read.
  - Event handlers read without subscribing.
  - `Get` is handled outside the app's handler, so it also works inside handler clauses.
- **Computation.** A read atom computes in its own fiber inside `Eio.Cancel.sub`. Recomputing cancels the previous run and keeps feeding the same pending promise, so waiters are never stranded.
  - Previous subscriptions are held until the new run finishes, so atoms read after an await do not flap between unmount and mount.
  - A table of what each computation is waiting on detects cycles.
- **Propagation.** When a value changes, `announce` sorts the dependent read atoms topologically and recomputes each stale one once. Only then does it notify views and `sub_atom` listeners.
- **Ending a store.** `with_store` cancels its fibers when it ends and abandons in-flight work, so a store can be reused.

### Rendering

- **Regions.** A region is drawn between two comment markers, so no wrapper element is needed. That keeps lists and tables valid HTML.
  - Each draw runs the view function in a fiber and subscribes to what it reads.
  - Redraws are batched after `Eio.Fiber.yield` and run outer regions first.
- **Diffing.** The previous tree of instances is diffed against the new one.
  - Text nodes are updated in place.
  - Elements with the same tag and key are kept, and their attributes and children are diffed.
  - Children are matched by key, or, without one, by their slot: their position before flattening, with nested splices addressed by path, so an `El.void` keeps its place like React's `null` and siblings after a conditional child are not recreated. Moves use a longest increasing subsequence.
  - Foreign nodes are left in place.
- **Attributes** are set in parser order: `type` first, `src` last. Namespaced attributes are set with `setAttributeNS`. Properties are never synchronised. The one exception is `muted` on creation, because the parser creates media elements with it.
- **Suspense.** Waits and errors inside memo and keyed regions are passed to the nearest suspense, which handles them after its own draw. Revealed content is hidden with `display: none`, and restored once the wait ends.
- **Transitions.** Regions redrawn only by transition updates are dry-run first: their view functions run without touching the DOM. When nothing they read is pending any more, all of them are drawn in one synchronous pass. View functions only read atoms, so a dry run has no effects.
- **Events.** Each element gets one real listener per event name, stored in a `WeakMap`. The synchronous stage runs inside the listener. The returned action goes onto an `Eio.Stream`, and `run` spawns a fiber for each action in order.

## Project layout

| Path | Contents |
|---|---|
| `lib/uuu.ml`, `lib/uuu.mli` | the library's main module and its public interface |
| `lib/atom.ml` | atoms and stores |
| `lib/node.ml` | the view tree built by `El` and `At` |
| `lib/render.ml` | drawing regions and diffing against the DOM |
| `lib/at.ml`, `lib/el.ml` | the `At` and `El` builders (htmlit-style) |
| `examples/` | examples and a small dev server (`serve.ml`, cohttp-eio) |
| `perf/` | performance tests: atom propagation in node (`atom/`) and js-framework-benchmark operations in headless Chrome (`rows/`, `browser.mjs`) |
| `lib/stm/` | `uuu.stm`, qcheck-stm tests of atoms (optional) |
| `lib/net/` | `uuu.net`, JSON as text for `rocq/Net.v`, the client's call (with an outbox, Net.v's, extracted), the server's answer, a simulated network and `agree` to check a server by hand (for the browser and a native server), and `uuu.net.fetch`, the client's call by fetch |
| `rocq/Uuu.v` | uuu's rules in Rocq (`step_atom` as `reachable`, `El.key` as `kept`, `El.suspense` as `no_fallback_again`), installed for specifications to require |
| `rocq/Net.v` | a client and a server over a network that loses and repeats messages: envelopes numbered by each client, the server's last reply per client, and that each job is served at most once whatever the network delivers; JSON, schemas and the envelopes as JSON, for an app's `Rpc.v`. Installed for specifications to require |
| `test/atom/` | atom tests, run in node through `Uuu.with_store` |
| `test/pages/` | pages that exercise the renderer (`regions`, `dom`, `view_transition`) |
| `test/browser.mjs` | headless Chrome checks over the examples and test pages (DevTools Protocol) |

## Not yet

- Performance comparisons. `make perf` measures uuu alone; comparing it against React + Jotai and fine-grained approaches such as Lwd, is still to do. A read-atom recompute costs about 9 µs in a release build: about 7 µs of CPS (closures and GC) and 1.5 µs for the fiber each computation runs in; building the app with `--effects=double-translation` makes the JS 23–28% larger without speeding up the atom benchmarks.
- Real code splitting for `lazy`.
- Server rendering and hydration.

## License

ISC. See [LICENSE](LICENSE).
