(* The smallest example: increment and decrement a primitive atom *)

(* ===== model: state ===== *)

let count_atom = Uuu.atom 0

(* ===== view: the HTML of the whole page. Clicks read and write the atom ===== *)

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

(* ===== start ===== *)

let () = Uuu.run ~view ()
