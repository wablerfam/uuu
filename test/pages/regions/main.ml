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

(* An inline ref (a new function on every draw). Writes attach and detach to window.inlineRefs *)
let inline_ref name el =
  let log = Jv.get Jv.global "inlineRefs" in
  let log = if Jv.is_undefined log then Jv.of_list Fun.id [] else log in
  Jv.set Jv.global "inlineRefs" log;
  ignore (Jv.call log "push" [| Jv.of_string ("attach " ^ name) |]);
  ignore el;
  fun () -> ignore (Jv.call log "push" [| Jv.of_string ("detach " ^ name) |])

(* The first reveal of a suspense whose fallback and content are both memos. The content must not take over the fallback *)
let reveal_count_atom = Uuu.atom 0

let reveal_atom =
  Uuu.read_atom (fun () ->
      let count = Uuu.get_atom reveal_count_atom in
      Eio_brr.G.set_timeout ~ms:200;
      count)

let reveal_fallback_view () =
  Uuu.El.span ~at:[ Uuu.At.id "reveal-fallback" ] [ Uuu.El.txt " reveal loading" ]

let reveal_view () =
  Uuu.El.span ~at:[ Uuu.At.id "reveal" ] [ Uuu.El.txtf " reveal %d" (Uuu.get_atom reveal_atom) ]

let first_atom =
  Uuu.read_atom (fun () ->
      Eio_brr.G.set_timeout ~ms:200;
      0)

let first_fallback_ref el =
  Jv.set Jv.global "fallbackEl" (Brr.El.to_jv el);
  fun () -> ()

(* A suspense in error and a memo at the same place. Swapping must not keep the suspense's state *)
let swapped_atom = Uuu.atom false
let swapped_view () = Uuu.El.txt " swapped"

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
                 El.span ~at:[ At.ref (fun el -> inline_ref (string_of_int slow) el) ] [];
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
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom reveal_count_atom (`Update succ)) ]
        [ El.txt "reveal" ];
      El.suspense ~fallback:(El.txt " reveal outer loading")
        ~error:(fun _ -> El.txt " reveal outer error")
        (fun () ->
          El.suspense ~fallback:(El.memo reveal_fallback_view ())
            ~error:(fun _ -> El.txt " reveal error")
            (fun () -> El.memo reveal_view ()));
      (* The fallback element is kept on window.fallbackEl, to check that the content does not reuse it *)
      El.suspense
        ~fallback:
          (El.span
             ~at:[ At.id "first-fallback"; At.ref first_fallback_ref ]
             [ El.txt " first loading" ])
        ~error:(fun _ -> El.txt " first error")
        (fun () -> El.span ~at:[ At.id "first" ] [ El.txtf " first %d" (Uuu.get_atom first_atom) ]);
      El.button
        ~at:[ At.on Brr.Ev.click (fun _ () -> Uuu.set_atom swapped_atom (`Value true)) ]
        [ El.txt "swap" ];
      (if Uuu.get_atom swapped_atom then El.memo swapped_view ()
       else
         El.suspense ~fallback:(El.txt " swap loading")
           ~error:(fun _ -> El.txt " swap error")
           (fun () -> failwith "swap"));
    ]

let () = Uuu.run ~view ()
