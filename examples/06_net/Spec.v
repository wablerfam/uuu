(* The guestbook's client, on Api.v: load the notes, and post one at a time. The client runs step (Uuu.step_atom),
   extracted to spec.ml with Api.v *)

From Corelib Require Import Extraction ExtrOcamlBasic.
From Corelib Require PrimString.
Require Import Net Api.
Local Open Scope list_scope.

Record client := { notes : list entry; failed : option PrimString.string; busy : bool }.

(* What the user does (Post) and what comes back (Got, or Failed: the server could not read it) *)
Inductive cmd := Post (n : PrimString.string) | Got (r : reply) | Failed (e : PrimString.string).

(* At first the client loads the notes *)
Definition init : client * list job := ({| notes := nil; failed := None; busy := true |}, Load :: nil).

(* Whether a note can be posted now (for the button) *)
Definition can_post (s : client) := negb (busy s).

Definition step (s : client) (c : cmd) : client * list job :=
  match c with
  | Post n => if busy s then (s, nil) else ({| notes := notes s; failed := failed s; busy := true |}, Send n :: nil)
  | Got l => if busy s then ({| notes := l; failed := None; busy := false |}, nil) else (s, nil)
  | Failed e => if busy s then ({| notes := notes s; failed := Some e; busy := false |}, nil) else (s, nil)
  end.

(* The client asks one thing at a time: a job comes only when a post is taken, and it sends that note *)
Theorem jobs_one :
  forall s c,
  snd (step s c) = nil \/
  (busy s = false /\ busy (fst (step s c)) = true /\ exists n, c = Post n /\ snd (step s c) = Send n :: nil).
Proof.
  intros [ns f [|]] [n | l | e]; simpl; first [left; reflexivity | right; repeat split; eauto].
Qed.

(* A post newer than the client's last is served (Net.receive_first): the client shows the notes the server had, with
   the note last, numbered next *)
Theorem posted_shown : forall s n sv c k,
  can_post s = true -> newer k (option_map fst (lookup PrimString.eqb c (last sv))) = true ->
  match snd (receive PrimString.eqb serve sv c k (Send n)) with
  | Some r =>
      notes (fst (step (fst (step s (Post n))) (Got r))) = state sv ++ {| no := S (length (state sv)); note := n |} :: nil
  | None => False
  end.
Proof. intros [ns f [|]] n sv c k H N; [discriminate |]; rewrite receive_first by exact N; reflexivity. Qed.

Extraction "spec.ml" sent init can_post step start api_ask api_reply_to api_answer api_envelopes firsts in_order numbered.
