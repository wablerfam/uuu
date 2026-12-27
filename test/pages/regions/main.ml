(* A page that tests the order in which regions re-render (used by test/browser.mjs). Counts are exposed on window *)

let count name =
  let n = Jv.get Jv.global name in
  Jv.set Jv.global name (Jv.of_int (if Jv.is_undefined n then 1 else Jv.to_int n + 1))

(* A ref on content hidden by suspense. Writes to window.refs whether it is visible when called *)
let kept_ref el =
  let refs = Jv.get Jv.global "refs" in
  let refs = if Jv.is_undefined refs then Jv.of_list Fun.id [] else refs in
  Jv.set Jv.global "refs" refs;
  let display =
    Jv.to_string (Jv.get (Jv.get (Jv.get (Brr.El.to_jv el) "parentNode") "style") "display")
  in
  ignore (Jv.call refs "push" [| Jv.of_string ("attach " ^ display) |]);
  fun () -> ignore (Jv.call refs "push" [| Jv.of_string "detach" |])

let count_atom = Uuu.atom 0
let shown_atom = Uuu.atom true

(* An atom read after waiting. Counts mounts *)
let later_atom = Uuu.atom 0
let () = Uuu.on_mount_atom later_atom (fun () -> count "mounts")

let slow_atom =
  Uuu.read_atom (fun () ->
      let count = Uuu.get_atom count_atom in
      Eio_brr.G.set_timeout ~ms:200;
      count)

(* An atom that fails while fixed_atom is false *)
let fixed_atom = Uuu.atom false
let broken_atom = Uuu.read_atom (fun () -> if Uuu.get_atom fixed_atom then 1 else failwith "broken")

(* Waits or fails inside memo. Both go to the outer suspense (same as React memo) *)
let memo_slow_view () =
  Uuu.El.span ~at:[ Uuu.At.id "memo" ] [ Uuu.El.txtf "memo %d" (Uuu.get_atom slow_atom) ]

let memo_broken_view () = Uuu.El.txt (string_of_int (Uuu.get_atom broken_atom))

let view () =
  let open Uuu in
  El.div
    [
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom count_atom (`Update succ)) ]
        [ El.txt "bump" ];
      El.button
        ~at:
          [
            At.on Brr.Ev.click (fun _ () ->
                Uuu.start_transition (fun () -> Uuu.set_atom count_atom (`Update succ)));
          ]
        [ El.txt "transition" ];
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom shown_atom (`Update not)) ]
        [ El.txt "toggle" ];
      (if Uuu.get_atom shown_atom then
         El.suspense ~fallback:(El.txt " loading")
           ~error:(fun _ -> El.txt " error")
           (fun () ->
             let slow = Uuu.get_atom slow_atom in
             El.span
               ~at:[ At.id "slow" ]
               [
                 El.txtf "slow %d later %d" slow (Uuu.get_atom later_atom);
                 (* Hidden, not discarded, while waiting, so typed values remain *)
                 El.input ~at:[ At.id "kept"; At.ref kept_ref ] ();
               ])
       else El.void);
      (* Outside suspense. With a start_transition update, it changes together with the content inside suspense *)
      El.span ~at:[ At.id "count" ] [ El.txtf " count %d" (Uuu.get_atom count_atom) ];
      El.suspense ~fallback:(El.txt " memo loading")
        ~error:(fun _ -> El.txt " memo error")
        (fun () -> El.memo memo_slow_view ());
      El.suspense ~fallback:(El.txt " broken loading")
        ~error:(fun _ -> El.txt " broken error")
        (fun () -> El.memo memo_broken_view ());
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom fixed_atom (`Value true)) ]
        [ El.txt "fix" ];
      (* Waiting inside a fallback is handled by the outer suspense (same as React) *)
      El.suspense ~fallback:(El.txt " outer loading")
        ~error:(fun _ -> El.txt " outer error")
        (fun () ->
          El.suspense ~fallback:(El.memo memo_slow_view ())
            ~error:(fun _ -> El.txt " inner error")
            (fun () -> El.span [ El.txtf " inner %d" (Uuu.get_atom slow_atom) ]));
    ]

let () = Uuu.run ~view ()
