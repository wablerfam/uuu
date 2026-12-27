(* A page that tests view transitions (used by test/browser.mjs). One transition shows update, enter, exit and share elements plus an unchanged element,
   and records the called callbacks and cleanups in window.calls *)

let shown_atom = Uuu.atom false
let unrelated_atom = Uuu.atom 0

(* Appends each called callback to window.calls as 'case name kind', and each cleanup as 'cleanup case name' *)
let push line =
  let calls = Jv.get Jv.global "calls" in
  let calls = if Jv.is_undefined calls then [] else Jv.to_list Jv.to_string calls in
  Jv.set Jv.global "calls" (Jv.of_list Jv.of_string (calls @ [ line ]))

let log kind ~name ~types =
  push (Printf.sprintf "%s %s %s" kind name (String.concat "," types));
  fun () -> push (Printf.sprintf "cleanup %s %s" kind name)

let view () =
  let open Uuu in
  let shown = Uuu.get_atom shown_atom in
  El.div
    [
      El.button
        ~at:
          [
            At.on Brr.Ev.click (fun _ () ->
                Uuu.start_transition (fun () ->
                    Uuu.add_transition_type "toggle";
                    Uuu.set_atom shown_atom (`Update not)));
          ]
        [ El.txt "toggle" ];
      (* An update outside a transition. Does not use view transitions *)
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom unrelated_atom (`Update succ)) ]
        [ El.txt "urgent" ];
      (* The content changes, so update *)
      El.view_transition ~name:"kept" ~update:"kept" ~on_update:(log "update")
        (El.p [ El.txtf "shown %b" shown ]);
      (* Nothing changes, so no class and no callback *)
      El.view_transition ~name:"still" ~update:"still" ~on_update:(log "update")
        (El.p [ El.txt "still" ]);
      (* Elements that enter and exit *)
      (if shown then
         El.key "entered"
           (El.view_transition ~name:"entered" ~on_enter:(log "enter") (El.p [ El.txt "entered" ]))
       else
         El.key "exited"
           (El.view_transition ~name:"exited" ~on_exit:(log "exit") (El.p [ El.txt "exited" ])));
      (* An element with the same name exits and enters, so share *)
      (if shown then
         El.key "big"
           (El.view_transition ~name:"shared" ~share:"morph" ~on_share:(log "share")
              (El.h3 [ El.txt "shared big" ]))
       else
         El.key "small"
           (El.view_transition ~name:"shared" ~share:"morph" ~on_share:(log "share")
              (El.span [ El.txt "shared small" ])));
      El.p [ El.txtf "unrelated %d" (Uuu.get_atom unrelated_atom) ];
    ]

let () = Uuu.run ~view ()
