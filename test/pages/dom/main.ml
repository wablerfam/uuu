(* A page that tests how the DOM is built (used by test/browser.mjs). Checks that it matches what the same HTML markup would give *)

let order_atom = Uuu.atom [ "a"; "b"; "c"; "d"; "e" ]
let tick_atom = Uuu.atom 0
let clicks_atom = Uuu.atom 0
let target_atom = Uuu.atom ""
let shown_atom = Uuu.atom true

(* Writes to window.log (checks refs and event options) *)
let log message =
  if Jv.is_undefined (Jv.get Jv.global "log") then Jv.set Jv.global "log" (Jv.of_list Fun.id []);
  ignore (Jv.call (Jv.get Jv.global "log") "push" [| Jv.of_string message |])

(* Called after insertion into the DOM; moves focus. A top-level function, so re-rendering does not call it again *)
let focus_ref el =
  log (if Jv.to_bool (Jv.get (Brr.El.to_jv el) "isConnected") then "attach connected" else "attach");
  Brr.El.set_has_focus true el;
  fun () -> log "detach"

(* A tuple passed to memo, created on every render. Exposes the render count on window *)
let pair_view (name, n) =
  let renders = Jv.get Jv.global "pairRenders" in
  Jv.set Jv.global "pairRenders"
    (Jv.of_int (if Jv.is_undefined renders then 1 else Jv.to_int renders + 1));
  Uuu.El.span [ Uuu.El.txtf "%s%d" name n ]

let rotate = function first :: rest -> rest @ [ first ] | [] -> []

let view () =
  let open Uuu in
  let order = Uuu.get_atom order_atom in
  El.div
    [
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom order_atom (`Update rotate)) ]
        [ El.txt "rotate" ];
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom tick_atom (`Update succ)) ]
        [ El.txt "tick" ];
      (* With two handlers attached, both are called *)
      El.button
        ~at:
          [
            At.on Brr.Ev.click (fun _ () -> Uuu.set_atom clicks_atom (`Update succ));
            At.on Brr.Ev.click (fun _ () -> Uuu.set_atom clicks_atom (`Update succ));
          ]
        [ El.txt "dup" ];
      (* currentTarget can only be read during the event *)
      El.button
        ~at:
          [
            At.id "target";
            At.on Brr.Ev.click (fun ev ->
                let id = Jv.to_string (Jv.get (Jv.get (Brr.Ev.to_jv ev) "currentTarget") "id") in
                fun () -> Uuu.set_atom target_atom (`Value id));
          ]
        [ El.txt "target" ];
      El.p
        ~at:[ At.id "state" ]
        [ El.txtf "clicks %d target %s" (Uuu.get_atom clicks_atom) (Uuu.get_atom target_atom) ];
      (* An input inside a moved child keeps focus (moveBefore) *)
      El.ul
        ~at:[ At.id "list" ]
        (List.map (fun name -> El.key name (El.li [ El.txt name; El.input () ])) order);
      (if Uuu.get_atom shown_atom then El.input ~at:[ At.id "ref"; At.ref focus_ref ] ()
       else El.void);
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom shown_atom (`Update not)) ]
        [ El.txt "hide" ];
      (* addEventListener options. capture runs before the child, passive ignores preventDefault, once runs only once *)
      El.div
        ~at:
          [
            At.on ~capture:true Brr.Ev.click (fun _ ->
                log "capture";
                fun () -> ());
          ]
        [
          El.button
            ~at:
              [
                At.id "inner";
                At.on ~passive:true Brr.Ev.click (fun ev ->
                    Brr.Ev.prevent_default ev;
                    fun () -> ());
                At.on Brr.Ev.click (fun ev ->
                    log ("bubble " ^ string_of_bool (Brr.Ev.default_prevented ev));
                    fun () -> ());
                At.on ~once:true Brr.Ev.click (fun _ ->
                    log "once";
                    fun () -> ());
              ]
            [ El.txt "inner" ];
        ];
      El.div
        ~at:[ At.id "splice" ]
        (List.map
           (fun name -> El.key name (El.splice [ El.txt (name ^ "1"); El.txt (name ^ "2") ]))
           order);
      El.select
        ~at:[ At.id "select" ]
        (List.map
           (fun name ->
             El.option ~at:[ At.value name; At.if' (name = "b") At.selected ] [ El.txt name ])
           [ "a"; "b"; "c" ]);
      (* Re-rendering after typing does not touch the current value *)
      El.input ~at:[ At.id "typed"; At.value ("tick " ^ string_of_int (Uuu.get_atom tick_atom)) ] ();
      El.v "svg"
        ~at:[ At.id "svg" ]
        [ El.unsafe_raw "<circle id='c' r='5'/>"; El.v "use" ~at:[ At.v "xlink:href" "#c" ] [] ];
      El.v "template" ~at:[ At.id "template" ] [ El.span [ El.txt "in template" ] ];
      El.v "table" ~at:[ At.id "table" ] [ El.v "tr" [ El.v "td" [ El.txt "cell" ] ] ];
      (* Unkeyed children are matched by their position before flattening. Toggling an earlier child or changing the length of a list does not recreate later children (same as React) *)
      El.div
        ~at:[ At.id "slots" ]
        [
          (if Uuu.get_atom tick_atom mod 2 = 1 then El.span [ El.txt "odd" ] else El.void);
          El.input ~at:[ At.id "after-void" ] ();
          El.splice (List.init (Uuu.get_atom tick_atom mod 3) (fun _ -> El.txt "x"));
          El.input ~at:[ At.id "after-splice" ] ();
        ];
      El.details
        ~at:
          [
            At.id "details";
            At.true' "open";
            At.v "data-tick" (string_of_int (Uuu.get_atom tick_atom));
          ]
        [ El.summary [ El.txt "summary" ]; El.txt "details" ];
      El.video ~at:[ At.id "video"; At.true' "muted" ] [];
      El.v "DIV" ~at:[ At.id "upper" ] [];
      El.memo pair_view (string_of_int 1, 1);
      El.img ~at:[ At.id "img"; At.v "src" "data:,"; At.v "loading" "lazy"; At.v "alt" "" ] ();
    ]

let () = Uuu.run ~view ()
