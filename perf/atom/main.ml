(* Measures atom performance in node. Each case repeats the same operation in a new store and prints the median *)

let now () = Brr.Performance.now_ms Brr.G.performance

(* Runs f repeat times, each in a new store, and prints the median time (ms) *)
let measure name ?(repeat = 5) f =
  let times =
    List.init repeat (fun _ ->
        Uuu.with_store (Uuu.create_store ()) (fun () ->
            let start = now () in
            f ();
            now () -. start))
  in
  let median = List.nth (List.sort compare times) (repeat / 2) in
  Printf.printf "%9.2f ms  %s\n%!" median name

(* Runs other fibers (read atom computations) until n notifications arrive *)
let until_notified notified n =
  while !notified < n do
    Eio.Fiber.yield ()
  done

let () =
  Eio_brr.start @@ fun () ->
  measure "create: create and read 10,000 value atoms" (fun () ->
      for i = 1 to 10_000 do
        ignore (Uuu.get_atom (Uuu.atom i))
      done);
  measure "write: write 10,000 times to a subscribed atom" (fun () ->
      let count_atom = Uuu.atom 0 in
      let notified = Stdlib.ref 0 in
      let (_ : unit -> unit) = Uuu.sub_atom count_atom (fun () -> incr notified) in
      for i = 1 to 10_000 do
        Uuu.set_atom count_atom (`Value i)
      done;
      until_notified notified 10_000);
  measure "chain: write 100 times to the root of a 1,000-deep chain of read atoms" (fun () ->
      let root_atom = Uuu.atom 0 in
      let leaf_atom =
        List.fold_left
          (fun atom _ -> Uuu.read_atom (fun () -> Uuu.get_atom atom + 1))
          (Uuu.read_atom (fun () -> Uuu.get_atom root_atom))
          (List.init 999 Fun.id)
      in
      let notified = Stdlib.ref 0 in
      let (_ : unit -> unit) = Uuu.sub_atom leaf_atom (fun () -> incr notified) in
      ignore (Uuu.get_atom leaf_atom);
      for i = 1 to 100 do
        Uuu.set_atom root_atom (`Value i);
        until_notified notified i
      done);
  measure "fan: subscribe to 1,000 atoms reading one atom, write 100 times" (fun () ->
      let root_atom = Uuu.atom 0 in
      let notified = Stdlib.ref 0 in
      List.iter
        (fun i ->
          let atom = Uuu.read_atom (fun () -> Uuu.get_atom root_atom + i) in
          let (_ : unit -> unit) = Uuu.sub_atom atom (fun () -> incr notified) in
          ignore (Uuu.get_atom atom))
        (List.init 1_000 Fun.id);
      for i = 1 to 100 do
        Uuu.set_atom root_atom (`Value i);
        until_notified notified (i * 1_000)
      done);
  measure "diamond: subscribe to an atom summing 100 atoms, write 100 times" (fun () ->
      let root_atom = Uuu.atom 0 in
      let middle_atoms =
        List.init 100 (fun i -> Uuu.read_atom (fun () -> Uuu.get_atom root_atom + i))
      in
      let sum_atom =
        Uuu.read_atom (fun () ->
            List.fold_left (fun sum atom -> sum + Uuu.get_atom atom) 0 middle_atoms)
      in
      let notified = Stdlib.ref 0 in
      let (_ : unit -> unit) = Uuu.sub_atom sum_atom (fun () -> incr notified) in
      ignore (Uuu.get_atom sum_atom);
      for i = 1 to 100 do
        Uuu.set_atom root_atom (`Value i);
        until_notified notified i
      done)
