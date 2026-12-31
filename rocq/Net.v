(* A client and a server over a network that may lose a message, deliver it again later, or deliver it after newer
   ones. Each client numbers its jobs, and sends each in an envelope with its name and number until the reply to it
   comes back, and only then the next; the server keeps, for each client, the number of the last job it served and its
   reply, so it answers that one again without serving it, and gives no reply to an older one. Proved here, for any
   server: whatever the network delivers, the server's state is that of serving once each job newer than its client's
   last (once), and when each client sends one job at a time, that of serving the first delivery of each envelope once,
   in the order they first came (each_once). A browser does send them so (in_order_go): it keeps the envelopes not yet
   answered in an outbox, across its pages, and sends only the oldest (served_once). So a job is done at most once
   however often it is sent, the server need not be idempotent, and it keeps one reply per client (one_each_run), not
   one per job.

   What is sent is JSON, and its shape is written here too (schemas), so an app's Rpc.v says every job, every reply
   and what they look like: an envelope is {"client": ..., "seq": ..., "job": ...} and its reply {"client": ...,
   "seq": ..., "reply": ...}, and the server's answer reads one and writes the other. Extracted, json is uuu.net's
   Uuu_net.json, which turns it into text. Installed with uuu (lib/uuu/rocq/Net.v): an app copies it next to its Rpc.v
   with %{lib:uuu:rocq/Net.v}. It needs Rocq's standard library (rocq-stdlib). The schemas an app derives are proved to
   read back what they write (Roundtrip, derive_roundtrip), so the server reads what the client sends (read_ask,
   envelopes_asks: so served_once holds of the JSON a browser sends), and the client the server's reply
   (reply_to_replied). A call is a job and what its reply says (the weather of a Weather reply), and the server proved
   to answer it so (answers) gives the client that (reply_of_answers). A job the app says only reads (reads, proved
   with only_reads) may be sent as a query instead, at any time and without a number: the server serves it and keeps
   nothing (answer_query), so what holds of the envelopes holds with queries among them.

   Assumed, not proved:
   - The server keeps its state and the last reply of each client together, and they last (in one transaction, if it
     keeps them in a database): a server that forgets them when it restarts serves a job sent again a second time.
   - A client's name is known only to it: there is no authentication, so one who sends with another's name and a
     higher number makes that client's next jobs 409, and gets the reply to its last one.
   - The model of the clients is one browser, whose pages come one after another. Pages open at once share the outbox
     in localStorage without a lock, and other browsers are left out (each would be one more client, in order of its
     own, but that is not proved).
   - The server keeps the last reply of each client forever: one more for each page opened.
   - A 4xx comes from the server, having received the envelope: the client takes it out of the outbox (Reply), as with
     a reply. An envelope of a page closed taken out so (as when a new version of the API refuses those of the old) is
     told to the app (uuu.net's outbox drop), but its job is not done.
   - A 5xx but 502, 503 and 504, 5 times, the client takes as the server's failure on the envelope and takes it out
     too, so it does not stop the ones after it. If the server failed before receiving it, a copy coming later, after
     newer ones, is not in order, and of what the server gets only once holds, not each_once (uuu.net's tests check
     once then): the copy is not served (409) when its page went on, but may be when its page was closed, after the
     newer jobs of the next pages.
   - A client waits as long as the server cannot be reached, sending again every 3 s at most, or gives up after as
     many tries as it is told: its envelopes stay in the outbox, sent first by its next call, so a job it gave up on
     may still be done. *)

From Corelib Require Import Extraction.
From Corelib Require ListDef PrimString.
From Corelib Require PrimFloat Uint63Axioms.
From Stdlib Require Import Arith Bool ZArith Lia ExtrOcamlZInt.
From Stdlib Require PString List.
Import (notations) PrimString.
Local Open Scope list_scope.
Local Open Scope bool_scope.

Section Envelopes.

(* A client (same tells them apart), the server's state, a job and its reply. Each client numbers its jobs, one after
   another and higher each time *)
Context {C S J R : Type} (same : C -> C -> bool) (same_eq : forall a b, same a b = true -> a = b).
Context (serve : S -> J -> S * R).

(* The server's state, and for each client the number of the last job it served and its reply: one per client *)
Record server := { state : S; last : list (C * nat * R) }.

Definition start (s : S) := {| state := s; last := nil |}.

Fixpoint lookup (c : C) (m : list (C * nat * R)) : option (nat * R) :=
  match m with nil => None | (c', n, r) :: m => if same c c' then Some (n, r) else lookup c m end.

Fixpoint forget (c : C) (m : list (C * nat * R)) : list (C * nat * R) :=
  match m with nil => nil | (c', n, r) :: m => if same c c' then forget c m else (c', n, r) :: forget c m end.

(* Whether n is newer than a client's last number *)
Definition newer (n : nat) (o : option nat) : bool := match o with None => true | Some m => Nat.ltb m n end.

(* The server receives an envelope: a newer job is served, the last one answered again with its reply, and an older
   one gets no reply (None), as its client has gone on *)
Definition receive (sv : server) (c : C) (n : nat) (j : J) : server * option R :=
  if newer n (option_map fst (lookup c (last sv))) then
    let (s, r) := serve (state sv) j in ({| state := s; last := (c, n, r) :: forget c (last sv) |}, Some r)
  else (sv, match lookup c (last sv) with Some (m, r) => if Nat.eqb m n then Some r else None | None => None end).

(* What the network delivers, in the order it does: any envelopes the clients sent, each any number of times *)
Fixpoint run (sv : server) (ds : list (C * nat * J)) : server :=
  match ds with nil => sv | (c, n, j) :: ds => run (fst (receive sv c n j)) ds end.

(* ===== what the server does, by the deliveries ===== *)

(* The last number of a client in what has been served, newest first *)
Fixpoint latest (c : C) (k : list (C * nat)) : option nat :=
  match k with nil => None | (c', n) :: k => if same c c' then Some n else latest c k end.

(* The jobs newer than their client's last, but those in k *)
Fixpoint fresh (k : list (C * nat)) (ds : list (C * nat * J)) : list J :=
  match ds with
  | nil => nil
  | (c, n, j) :: ds => if newer n (latest c k) then j :: fresh ((c, n) :: k) ds else fresh k ds
  end.

Fixpoint seen (c : C) (n : nat) (k : list (C * nat)) : bool :=
  match k with nil => false | (c', n') :: k => if same c c' && Nat.eqb n n' then true else seen c n k end.

(* The jobs of the first delivery of each envelope, but those in k *)
Fixpoint firsts (k : list (C * nat)) (ds : list (C * nat * J)) : list J :=
  match ds with nil => nil | (c, n, j) :: ds => if seen c n k then firsts k ds else j :: firsts ((c, n) :: k) ds end.

(* Each client sends a job after the reply to the one before: an envelope first comes newer than its client's last *)
Fixpoint in_order (k : list (C * nat)) (ds : list (C * nat * J)) : bool :=
  match ds with
  | nil => true
  | (c, n, _) :: ds => if seen c n k then in_order k ds else newer n (latest c k) && in_order ((c, n) :: k) ds
  end.

(* Serving jobs one after another *)
Fixpoint apply (s : S) (js : list J) : S := match js with nil => s | j :: js => apply (fst (serve s j)) js end.

Fixpoint keys (m : list (C * nat * R)) : list (C * nat) := match m with nil => nil | (c, n, _) :: m => (c, n) :: keys m end.

Lemma latest_keys : forall c m, latest c (keys m) = option_map fst (lookup c m).
Proof. intros c m; induction m as [| [[c' n] r] m IH]; simpl; [reflexivity | destruct (same c c'); auto]. Qed.

Lemma latest_forget : forall c c' m, same c' c = false -> latest c' (keys (forget c m)) = latest c' (keys m).
Proof.
  intros c c' m H; induction m as [| [[c'' n] r] m IH]; simpl; [reflexivity |].
  destruct (same c c'') eqn:E; simpl; [rewrite <- (same_eq _ _ E), H; exact IH | rewrite IH; reflexivity].
Qed.

Lemma fresh_ext : forall ds k k', (forall c, latest c k = latest c k') -> fresh k ds = fresh k' ds.
Proof.
  intros ds; induction ds as [| [[c n] j] ds IH]; intros k k' H; simpl; [reflexivity |].
  rewrite H; destruct (newer n (latest c k')); [| apply IH; exact H].
  f_equal; apply IH; intros c'; simpl; destruct (same c' c); [reflexivity | apply H].
Qed.

(* Whatever the network delivers, the server's state is that of serving once each job newer than its client's last *)
Theorem once : forall sv ds, state (run sv ds) = apply (state sv) (fresh (keys (last sv)) ds).
Proof.
  intros sv ds; revert sv; induction ds as [| [[c n] j] ds IH]; intros sv; simpl; [reflexivity |].
  unfold receive; rewrite <- latest_keys; destruct (newer n (latest c (keys (last sv)))); [| apply IH].
  destruct (serve (state sv) j) as [s r] eqn:E; simpl; rewrite IH, E; simpl; f_equal; apply fresh_ext.
  intros c'; simpl; destruct (same c' c) eqn:Q; [reflexivity | apply latest_forget; exact Q].
Qed.

Corollary once_from_start : forall s ds, state (run (start s) ds) = apply s (fresh nil ds).
Proof. intros s ds; exact (once (start s) ds). Qed.

(* What has been served: every envelope in k is not newer than its client's last *)
Definition settled (k : list (C * nat)) := forall c n, seen c n k = true -> newer n (latest c k) = false.

Lemma settled_add : forall k c n, settled k -> newer n (latest c k) = true -> settled ((c, n) :: k).
Proof.
  intros k c n H N c' n' S'; simpl in *; destruct (same c' c) eqn:Q; simpl in S' |- *.
  - rewrite (same_eq _ _ Q) in *; destruct (Nat.eqb n' n) eqn:E; [apply Nat.eqb_eq in E; subst; apply Nat.ltb_irrefl |].
    specialize (H c n' S'); destruct (latest c k) as [m |]; [| discriminate]; simpl in H, N.
    apply Nat.ltb_ge in H; apply Nat.ltb_lt in N; apply Nat.ltb_ge; lia.
  - exact (H c' n' S').
Qed.

(* When each client sends one job at a time, the jobs served are the first delivery of each envelope *)
Theorem fresh_firsts : forall ds k, settled k -> in_order k ds = true -> fresh k ds = firsts k ds.
Proof.
  intros ds; induction ds as [| [[c n] j] ds IH]; intros k H O; simpl in *; [reflexivity |].
  destruct (seen c n k) eqn:S'.
  - rewrite (H c n S'); apply IH; assumption.
  - destruct (newer n (latest c k)) eqn:N; [| discriminate]; simpl in O.
    f_equal; apply IH; [apply settled_add |]; assumption.
Qed.

Corollary each_once :
  forall s ds, in_order nil ds = true -> state (run (start s) ds) = apply s (firsts nil ds).
Proof.
  intros s ds O; rewrite once_from_start; f_equal; apply fresh_firsts; [| exact O].
  intros c n S'; discriminate.
Qed.

(* ===== what the client gets ===== *)

(* The last envelope of a client is answered with its reply again, and nothing changes *)
Theorem receive_again : forall sv c n j r, lookup c (last sv) = Some (n, r) -> receive sv c n j = (sv, Some r).
Proof. intros sv c n j r H; unfold receive; rewrite H; simpl; rewrite Nat.ltb_irrefl, Nat.eqb_refl; reflexivity. Qed.

(* A newer one is served, and its reply remembered *)
Theorem receive_first :
  forall sv c n j, newer n (option_map fst (lookup c (last sv))) = true ->
  receive sv c n j = ({| state := fst (serve (state sv) j); last := (c, n, snd (serve (state sv) j)) :: forget c (last sv) |},
                      Some (snd (serve (state sv) j))).
Proof. intros sv c n j H; unfold receive; rewrite H; destruct (serve (state sv) j); reflexivity. Qed.

(* The server keeps one reply per client *)
Fixpoint one_each (m : list (C * nat * R)) : Prop :=
  match m with nil => True | (c, _, _) :: m => lookup c m = None /\ one_each m end.

Lemma lookup_forget : forall c m, lookup c (forget c m) = None.
Proof. intros c m; induction m as [| [[c' n] r] m IH]; simpl; [reflexivity |]; destruct (same c c') eqn:E; simpl; [exact IH | rewrite E; exact IH]. Qed.

Lemma forget_none : forall c c' m, lookup c' m = None -> lookup c' (forget c m) = None.
Proof.
  intros c c' m; induction m as [| [[c'' n] r] m IH]; simpl; [reflexivity |]; intros H.
  destruct (same c' c'') eqn:E; [discriminate |]; destruct (same c c''); simpl; [| rewrite E]; exact (IH H).
Qed.

Lemma forget_one_each : forall c m, one_each m -> one_each (forget c m).
Proof.
  intros c m; induction m as [| [[c' n] r] m IH]; simpl; [trivial |]; intros [L O].
  destruct (same c c'); simpl; [| split; [apply forget_none; exact L |]]; exact (IH O).
Qed.

Theorem one_each_run : forall sv ds, one_each (last sv) -> one_each (last (run sv ds)).
Proof.
  intros sv ds; revert sv; induction ds as [| [[c n] j] ds IH]; intros sv H; simpl; [exact H |].
  apply IH; unfold receive; destruct (newer n (option_map fst (lookup c (last sv)))); [| exact H].
  destruct (serve (state sv) j); simpl; split; [apply lookup_forget | apply forget_one_each; exact H].
Qed.

End Envelopes.

(* ===== the clients =====
   A browser keeps the envelopes it has not got a reply to (its outbox, kept across its pages) and sends only the
   oldest, again and again, until its reply comes; a job asked is put last. Its page has a name of its own, and numbers
   its jobs from 1. Proved: whatever the network does with what is sent (loses it, delivers it again, late, or after
   newer ones) and however often the page is closed and opened again, what the server gets is in order (in_order), so
   each_once holds of it *)

(* The outbox: a job is put last, the oldest envelope is sent, and taken out when its reply comes. uuu.net's call runs
   these, extracted (lib/net/net_outbox.ml) *)
Definition push {E} (q : list E) (e : E) : list E := q ++ e :: nil.
Definition oldest {E} (q : list E) : option E := match q with e :: _ => Some e | nil => None end.
Definition pop {E} (q : list E) : list E := match q with _ :: q => q | nil => nil end.

Section Clients.

Context {C J : Type} (same : C -> C -> bool) (same_eq : forall a b, same a b = true -> a = b)
  (same_refl : forall a, same a a = true).

(* The browser (its outbox, oldest first, and its page's name and last number), what has been sent (any of it may be
   delivered, any number of times), and what the server got, in order *)
Record world := { outbox : list (C * nat * J); me : C; seq : nat; wire : list (C * nat * J); delivered : list (C * nat * J) }.

(* The app asks a job, the page sends the oldest envelope, the network delivers something sent, the answer to the
   oldest comes back (its reply, the server's 409 or another 4xx, or the server's failure), or the page is closed and a
   new one opened with a new name *)
Inductive event := Ask (j : J) | Send | Deliver (i : nat) | Reply | Reload (c : C).

Definition add (k : list (C * nat)) (e : C * nat * J) := let '(c, n, _) := e in if seen same c n k then k else (c, n) :: k.

Fixpoint after (k : list (C * nat)) (ds : list (C * nat * J)) := match ds with nil => k | e :: ds => after (add k e) ds end.

(* What the server has got, as in_order counts it *)
Definition known (w : world) := after nil (delivered w).

(* The numbers of c in k are at most m *)
Fixpoint below (c : C) (m : nat) (k : list (C * nat)) : bool :=
  match k with nil => true | (c', n) :: k => (negb (same c c') || Nat.leb n m) && below c m k end.

Definition change_outbox w q := {| outbox := q; me := me w; seq := seq w; wire := wire w; delivered := delivered w |}.

Definition act (w : world) (e : event) : world :=
  match e with
  | Ask j =>
      {| outbox := push (outbox w) (me w, S (seq w), j); me := me w; seq := S (seq w); wire := wire w;
         delivered := delivered w |}
  | Send =>
      match oldest (outbox w) with
      | Some e => {| outbox := outbox w; me := me w; seq := seq w; wire := e :: wire w; delivered := delivered w |}
      | None => w
      end
  | Deliver i =>
      match List.nth_error (wire w) i with
      | Some e => {| outbox := outbox w; me := me w; seq := seq w; wire := wire w; delivered := delivered w ++ e :: nil |}
      | None => w
      end
  | Reply =>
      match oldest (outbox w) with
      | Some (c, n, _) => if seen same c n (known w) then change_outbox w (pop (outbox w)) else w
      | None => w
      end
  | Reload c =>
      if below c 0 (known w) && below c 0 (keys (outbox w)) then
        {| outbox := outbox w; me := c; seq := 0; wire := wire w; delivered := delivered w |}
      else w
  end.

Fixpoint go (w : world) (es : list event) : world := match es with nil => w | e :: es => go (act w e) es end.

Definition begin (c : C) : world := {| outbox := nil; me := c; seq := 0; wire := nil; delivered := nil |}.

(* ===== why ===== *)

Definition fits (k : list (C * nat)) (e : C * nat * J) : bool := let '(c, n, _) := e in seen same c n k || newer n (latest same c k).

Lemma in_order_app : forall ds k e, in_order same k (ds ++ e :: nil) = in_order same k ds && fits (after k ds) e.
Proof.
  intros ds; induction ds as [| [[c n] j] ds IH]; intros k [[c' n'] j']; simpl.
  - destruct (seen same c' n' k); simpl; [reflexivity | apply andb_true_r].
  - destruct (seen same c n k); simpl; [apply IH | rewrite IH, andb_assoc; reflexivity].
Qed.

Lemma after_app : forall ds k e, after k (ds ++ e :: nil) = add (after k ds) e.
Proof. intros ds; induction ds as [| d ds IH]; intros k e; simpl; [reflexivity | apply IH]. Qed.

Lemma seen_add : forall k e c n, seen same c n k = true -> seen same c n (add k e) = true.
Proof. intros k [[c' n'] j] c n H; simpl; destruct (seen same c' n' k); simpl; [exact H | rewrite H; apply orb_true_r]. Qed.

Lemma below_newer : forall c m k, below c m k = true -> newer (S m) (latest same c k) = true.
Proof.
  intros c m k; induction k as [| [c' n] k IH]; simpl; [reflexivity |]; intros H; apply andb_prop in H as [H1 H2].
  destruct (same c c'); simpl in *; [apply Nat.leb_le in H1; apply Nat.ltb_lt; lia | exact (IH H2)].
Qed.

Lemma below_mono : forall c m k, below c m k = true -> below c (S m) k = true.
Proof.
  intros c m k; induction k as [| [c' n] k IH]; simpl; [reflexivity |]; intros H; apply andb_prop in H as [H1 H2].
  rewrite (IH H2), andb_true_r; destruct (same c c'); simpl in *; [apply Nat.leb_le in H1; apply Nat.leb_le; lia | reflexivity].
Qed.

Lemma below_app : forall c m a b, below c m (a ++ b) = below c m a && below c m b.
Proof. intros c m a b; induction a as [| [c' n] a IH]; simpl; [reflexivity | rewrite IH, andb_assoc; reflexivity]. Qed.

Lemma keys_app : forall (a b : list (C * nat * J)), keys (a ++ b) = keys a ++ keys b.
Proof. intros a b; induction a as [| [[c n] j] a IH]; simpl; [reflexivity | rewrite IH; reflexivity]. Qed.

Lemma below_after : forall c m q k, below c m k = true -> below c m (keys q) = true -> below c m (after k q) = true.
Proof.
  intros c m q; induction q as [| [[c' n] j] q IH]; intros k H1 H2; simpl in *; [exact H1 |].
  apply andb_prop in H2 as [H2 H3]; apply IH; [| exact H3].
  destruct (seen same c' n k); simpl; [exact H1 | rewrite H1, H2; reflexivity].
Qed.

(* What holds after any events: what has been sent the server has got, or it is the oldest envelope; the outbox, sent
   in order, would be in order; the page's numbers are at most its last *)
Definition good (w : world) : Prop :=
  (forall c n j, List.In (c, n, j) (wire w) ->
     seen same c n (known w) = true \/ match outbox w with h :: _ => h = (c, n, j) | nil => False end) /\
  in_order same (known w) (outbox w) = true /\
  below (me w) (seq w) (known w) = true /\ below (me w) (seq w) (keys (outbox w)) = true /\
  in_order same nil (delivered w) = true.

Lemma good_act : forall w e, good w -> good (act w e).
Proof.
  intros w ev G; destruct ev as [j | | i | | c]; unfold act, push, oldest, pop; simpl.
  - (* Ask *)
    destruct G as [W [O [B1 [B2 D]]]]; unfold good, known in *; simpl; repeat split.
    + intros c n j' H; destruct (W c n j' H) as [Hs | Hh]; [left; exact Hs | right].
      destruct (outbox w); [destruct Hh | exact Hh].
    + rewrite in_order_app, O; simpl; rewrite (below_newer _ _ _ (below_after _ _ _ _ B1 B2)), orb_true_r; reflexivity.
    + exact (below_mono _ _ _ B1).
    + rewrite keys_app, below_app, (below_mono _ _ _ B2); simpl; rewrite same_refl, Nat.leb_refl; reflexivity.
    + exact D.
  - (* Send *)
    destruct (outbox w) as [| h q] eqn:Q; [exact G |].
    destruct G as [W [O [B1 [B2 D]]]]; unfold good, known in *; simpl; rewrite Q in *; repeat split; try assumption.
    intros c n j [H | H]; [right; exact H | exact (W c n j H)].
  - (* Deliver *)
    destruct (List.nth_error (wire w) i) as [[[c n] j] |] eqn:N; [| exact G].
    destruct G as [W [O [B1 [B2 D]]]]; unfold good, known in *; simpl.
    pose proof (List.nth_error_In _ _ N) as I; rewrite after_app; simpl.
    assert (F : seen same c n (after nil (delivered w)) || newer n (latest same c (after nil (delivered w))) = true).
    { destruct (W c n j I) as [Hs | Hh]; [rewrite Hs; reflexivity |].
      destruct (outbox w) as [| h q]; [destruct Hh | subst h]; simpl in O.
      destruct (seen same c n _); [reflexivity | apply andb_prop in O as [O _]; rewrite O; reflexivity]. }
    destruct (seen same c n (after nil (delivered w))) eqn:S'.
    + repeat split; try assumption; rewrite in_order_app, D; simpl; rewrite S'; exact F.
    + destruct (W c n j I) as [Hs | Hh]; [rewrite Hs in S'; discriminate |].
      destruct (outbox w) as [| h q]; [destruct Hh | subst h]; simpl in O, B2; rewrite S' in O.
      apply andb_prop in O as [_ O]; apply andb_prop in B2 as [B3 B2]; repeat split; try assumption.
      * intros c' n' j' H; destruct (W c' n' j' H) as [Hs | Hh]; [left; simpl; rewrite Hs; apply orb_true_r | right; exact Hh].
      * simpl; rewrite same_refl, Nat.eqb_refl; exact O.
      * simpl; rewrite B3, B1; reflexivity.
      * simpl; rewrite B3, B2; reflexivity.
      * rewrite in_order_app, D; simpl; rewrite S'; exact F.
  - (* Reply *)
    destruct (outbox w) as [| [[c n] j] q] eqn:Q; [exact G |].
    destruct (seen same c n (known w)) eqn:S'; [| exact G].
    destruct G as [W [O [B1 [B2 D]]]]; unfold good, known in *; simpl; rewrite Q in *; repeat split; try assumption.
    + intros c' n' j' H; destruct (W c' n' j' H) as [Hs | Hh]; [left; exact Hs | left].
      injection Hh as -> -> ->; exact S'.
    + simpl in O; rewrite S' in O; exact O.
    + simpl in B2; apply andb_prop in B2 as [_ B2]; exact B2.
  - (* Reload *)
    destruct (below c 0 (known w) && below c 0 (keys (outbox w))) eqn:F; [| exact G].
    destruct G as [W [O [B1 [B2 D]]]]; apply andb_prop in F as [F1 F2]; unfold good, known in *; simpl.
    repeat split; assumption.
Qed.

Lemma good_go : forall es w, good w -> good (go w es).
Proof. intros es; induction es as [| e es IH]; intros w G; simpl; [exact G | apply IH, good_act, G]. Qed.

(* Whatever happens, what the server gets is in order *)
Theorem in_order_go : forall c es, in_order same nil (delivered (go (begin c) es)) = true.
Proof.
  intros c es; destruct (good_go es (begin c)) as [_ [_ [_ [_ D]]]]; [| exact D].
  unfold good, known; simpl; repeat split; intros; contradiction.
Qed.

End Clients.

(* So the server serves the first delivery of each envelope once, in the order they first came *)
Corollary served_once :
  forall {C S J R} (same : C -> C -> bool), (forall a b, same a b = true -> a = b) -> (forall a, same a a = true) ->
  forall (serve : S -> J -> S * R) s c es,
  let ds := delivered (go same (begin c) es) in state (run same serve (start s) ds) = apply serve s (firsts same nil ds).
Proof. intros C S J R same E Rf serve s c es ds; apply each_once; [exact E | apply in_order_go; exact Rf]. Qed.

(* ===== JSON ===== *)

Unset Elimination Schemes.

(* A number is an integer, or one with a fraction (a float) *)
Inductive json :=
  | Null
  | Bool (b : bool)
  | Int (z : Z)
  | Float (f : PrimFloat.float)
  | Text (s : PrimString.string)
  | List (l : list json)
  | Object (fields : list (PrimString.string * json)).

(* How a value is written to JSON, and read back (None when it is not one) *)
Record schema (X : Type) := { write : X -> json; read : json -> option X }.
Arguments write {X} s x.
Arguments read {X} s v.

Local Open Scope pstring_scope.

Definition text : schema PrimString.string :=
  {| write := Text; read := fun v => match v with Text s => Some s | _ => None end |}.

Definition integer : schema Z := {| write := Int; read := fun v => match v with Int z => Some z | _ => None end |}.

(* A natural number is an integer that is not negative *)
Definition number : schema nat :=
  {| write := fun n => Int (Z.of_nat n);
     read := fun v => match v with Int z => if Z.leb 0 z then Some (Z.to_nat z) else None | _ => None end |}.

(* An integer as a float (Float.of_int, extracted) *)
Definition float_of_Z (z : Z) : PrimFloat.float :=
  let f := PrimFloat.of_uint63 (Uint63Axioms.of_Z (Z.abs z)) in if Z.ltb z 0 then PrimFloat.opp f else f.

(* A float is written with a fraction (12.0), and an integer (12, as JavaScript writes 12.0) is read as one too *)
Definition decimal : schema PrimFloat.float :=
  {| write := Float; read := fun v => match v with Float f => Some f | Int z => Some (float_of_Z z) | _ => None end |}.

Fixpoint read_all {X} (s : schema X) (l : list json) : option (list X) :=
  match l with
  | nil => Some nil
  | v :: l => match read s v, read_all s l with Some x, Some xs => Some (x :: xs) | _, _ => None end
  end.

Definition list_of {X} (s : schema X) : schema (list X) :=
  {| write := fun xs => List (ListDef.map (write s) xs); read := fun v => match v with List l => read_all s l | _ => None end |}.

Fixpoint find {X} (name : PrimString.string) (l : list (PrimString.string * X)) : option X :=
  match l with nil => None | (k, v) :: l => if PrimString.eqb k name then Some v else find name l end.

(* A record's fields, by name. Fields it does not know are ignored *)
Record fields (X : Type) := { put : X -> list (PrimString.string * json); take : list (PrimString.string * json) -> option X }.
Arguments put {X} f x.
Arguments take {X} f l.

Definition last_field {X} (name : PrimString.string) (s : schema X) : fields X :=
  {| put := fun x => (name, write s x) :: nil; take := fun l => match find name l with Some v => read s v | None => None end |}.

Definition field {X Y} (name : PrimString.string) (s : schema X) (rest : fields Y) : fields (X * Y) :=
  {| put := fun p => (name, write s (fst p)) :: put rest (snd p);
     take := fun l => match find name l, take rest l with Some v, Some y => match read s v with Some x => Some (x, y) | None => None end | _, _ => None end |}.

(* A field that may be left out: None is not written, and a field left out or null is read as None *)
Definition optional_last {X} (name : PrimString.string) (s : schema X) : fields (option X) :=
  {| put := fun x => match x with Some x => (name, write s x) :: nil | None => nil end;
     take := fun l =>
       match find name l with
       | None => Some None
       | Some v => match read s v with Some x => Some (Some x) | None => match v with Null => Some None | _ => None end end
       end |}.

Definition optional {X Y} (name : PrimString.string) (s : schema X) (rest : fields Y) : fields (option X * Y) :=
  {| put := fun p => put (optional_last name s) (fst p) ++ put rest (snd p);
     take := fun l => match take (optional_last name s) l, take rest l with Some x, Some y => Some (x, y) | _, _ => None end |}.

Definition record {X} (f : fields X) : schema X :=
  {| write := fun x => Object (put f x); read := fun v => match v with Object l => take f l | _ => None end |}.

(* A variant's constructors: one without data is its name ("load"), one with data an object with its name ({"send": ...}) *)
Record case (X : Type) := { tag : PrimString.string; out : X -> option (option json); into : option json -> option X }.
Arguments tag {X} c.
Arguments out {X} c x.
Arguments into {X} c p.

Definition constant {X} (tag : PrimString.string) (x : X) (is_it : X -> bool) : case X :=
  {| tag := tag; out := fun y => if is_it y then Some None else None;
     into := fun p => match p with None => Some x | Some _ => None end |}.

Definition with_data {P X} (tag : PrimString.string) (s : schema P) (make : P -> X) (data : X -> option P) : case X :=
  {| tag := tag; out := fun y => match data y with Some p => Some (Some (write s p)) | None => None end;
     into := fun p => match p with Some v => match read s v with Some d => Some (make d) | None => None end | None => None end |}.

Fixpoint write_case {X} (cs : list (case X)) (x : X) : json :=
  match cs with
  | nil => Null
  | c :: cs => match out c x with Some None => Text (tag c) | Some (Some v) => Object ((tag c, v) :: nil) | None => write_case cs x end
  end.

Fixpoint read_case {X} (cs : list (case X)) (t : PrimString.string) (p : option json) : option X :=
  match cs with nil => None | c :: cs => if PrimString.eqb (tag c) t then into c p else read_case cs t p end.

Definition variant {X} (cs : list (case X)) : schema X :=
  {| write := write_case cs;
     read := fun v => match v with Text t => read_case cs t None | Object ((t, p) :: nil) => read_case cs t (Some p) | _ => None end |}.

(* Another shape: back to X to write, into Y after reading *)
Definition map_schema {X Y} (s : schema X) (into : X -> Y) (back : Y -> X) : schema Y :=
  {| write := fun y => write s (back y); read := fun v => match read s v with Some x => Some (into x) | None => None end |}.

(* The schema of a type, found by its type. An app derives those of its types with derive_json (at the end) *)
Class Json (X : Type) := json_schema : schema X.
#[export] Instance text_json : Json PrimString.string := text.
#[export] Instance integer_json : Json Z := integer.
#[export] Instance number_json : Json nat := number.
#[export] Instance decimal_json : Json PrimFloat.float := decimal.
#[export] Instance list_json {X} `{Json X} : Json (list X) := list_of json_schema.

(* ===== envelopes as JSON ===== *)

(* IDs are text *)
Lemma eqb_eq : forall a b, PrimString.eqb a b = true -> a = b.
Proof.
  intros a b H; unfold PrimString.eqb in H; destruct (PrimString.compare a b) eqn:C; try discriminate.
  exact (PString.compare_eq_correct _ _ C).
Qed.

Lemma eqb_refl : forall a, PrimString.eqb a a = true.
Proof. intros a; unfold PrimString.eqb; rewrite PString.compare_refl; reflexivity. Qed.

(* What a schema writes, it reads back. An app proves it of its types with derive_roundtrip (at the end) *)
Class Roundtrip X `{Json X} : Prop := roundtrip : forall x, read json_schema (write json_schema x) = Some x.

#[export] Instance text_roundtrip : Roundtrip PrimString.string.
Proof. intros x; reflexivity. Qed.

#[export] Instance integer_roundtrip : Roundtrip Z.
Proof. intros x; reflexivity. Qed.

#[export] Instance number_roundtrip : Roundtrip nat.
Proof.
  intros n; cbn; replace (Z.leb 0 (Z.of_nat n)) with true by (symmetry; apply Z.leb_le; lia).
  rewrite Nat2Z.id; reflexivity.
Qed.

#[export] Instance decimal_roundtrip : Roundtrip PrimFloat.float.
Proof. intros x; reflexivity. Qed.

#[export] Instance list_roundtrip {X} `{Roundtrip X} : Roundtrip (list X).
Proof.
  intros l; change (read_all json_schema (ListDef.map (write json_schema) l) = Some l).
  induction l as [| x l IH]; [reflexivity |]; cbn -[json_schema]; rewrite (roundtrip x), IH; reflexivity.
Qed.

(* A call: a job, and what its reply says (Get_weather, and the weather of a Weather reply). uuu.net's call takes one *)
Definition call (J R A : Type) : Type := (J * (R -> option A))%type.

Section Json.

Context {S J R : Type} (serve : S -> J -> S * R) (reads : J -> bool) `{Json J} `{Json R}.

Definition envelope : schema (PrimString.string * (nat * J)) :=
  record (field "client" text (field "seq" (@json_schema nat _) (last_field "job" (@json_schema J _)))).
Definition replied : schema (PrimString.string * (nat * R)) :=
  record (field "client" text (field "seq" (@json_schema nat _) (last_field "reply" (@json_schema R _)))).

(* A job that only reads may be sent as a query, {"query": ...}, without a number, at any time, and its reply is
   {"reply": ...}: the server serves it and does not keep what it did *)
Definition query_envelope : schema J := record (last_field "query" (@json_schema J _)).
Definition query_replied : schema R := record (last_field "reply" (@json_schema R _)).

(* The client: the envelope of its n-th job, and the reply to it *)
Definition ask (c : PrimString.string) (n : nat) (j : J) : json := write envelope (c, (n, j)).

Definition reply_to (c : PrimString.string) (n : nat) (v : json) : option R :=
  match read replied v with
  | Some (c', (n', r)) => if PrimString.eqb c c' && Nat.eqb n n' then Some r else None
  | None => None
  end.

(* The client: the query of a job that only reads (None for another), and the reply to it *)
Definition query (j : J) : option json := if reads j then Some (write query_envelope j) else None.
Definition queried (v : json) : option R := read query_replied v.

(* How the server answers: with a reply, that the envelope is older than its client's last, or that it is not one *)
Inductive answered := Replied (v : json) | Outdated | Unreadable.

(* The server: the answer to an envelope (Net.receive) *)
Definition answer (sv : server) (v : json) : server * answered :=
  match read envelope v with
  | Some (c, (n, j)) =>
      let (sv, r) := receive PrimString.eqb serve sv c n j in
      (sv, match r with Some r => Replied (write replied (c, (n, r))) | None => Outdated end)
  | None =>
      match read query_envelope v with
      | Some j => (sv, if reads j then Replied (write query_replied (snd (serve (state sv) j))) else Unreadable)
      | None => (sv, Unreadable)
      end
  end.

(* What the client sends, the server reads, and the reply it gives, the client reads, as the schemas read back what
   they write *)
Theorem read_ask : forall {_ : Roundtrip J} c n j, read envelope (ask c n j) = Some (c, (n, j)).
Proof. intros RJ c n j; cbn -[json_schema]; rewrite !roundtrip; reflexivity. Qed.

Theorem answer_ask : forall {_ : Roundtrip J} sv c n j,
  answer sv (ask c n j) =
  let (sv, r) := receive PrimString.eqb serve sv c n j in
  (sv, match r with Some r => Replied (write replied (c, (n, r))) | None => Outdated end).
Proof. intros RJ sv c n j; unfold answer; rewrite read_ask; reflexivity. Qed.

Theorem reply_to_replied : forall {_ : Roundtrip R} c n r, reply_to c n (write replied (c, (n, r))) = Some r.
Proof. intros RR c n r; unfold reply_to; cbn -[json_schema]; rewrite !roundtrip, eqb_refl, Nat.eqb_refl; reflexivity. Qed.

(* The jobs that the app says only read do not change the server's state *)
Definition only_reads := forall s j, reads j = true -> fst (serve s j) = s.

(* So a query is served as an envelope would be, but its reply is not kept: a query is not an envelope, so what holds
   of the envelopes delivered (answer_all_run) holds with queries among them *)
Theorem answer_query : forall {_ : Roundtrip J}, only_reads -> forall sv j, reads j = true ->
  forall q, query j = Some q ->
  answer sv q = (sv, Replied (write query_replied (snd (serve (state sv) j)))) /\ state sv = fst (serve (state sv) j).
Proof.
  intros RJ O sv j T q Q; unfold query in Q; rewrite T in Q; injection Q as <-; split; [| symmetry; apply O, T].
  unfold answer; cbn -[json_schema]; rewrite roundtrip, T; reflexivity.
Qed.

Theorem queried_replied : forall {_ : Roundtrip R} r, queried (write query_replied r) = Some r.
Proof. intros RR r; unfold queried; cbn -[json_schema]; rewrite roundtrip; reflexivity. Qed.

(* What the client takes of the reply to a call (uuu.net's call does so) *)
Definition reply_of {A} (k : call J R A) (c : PrimString.string) (n : nat) (v : json) : option A :=
  match reply_to c n v with Some r => snd k r | None => None end.

(* The server answers a call with a reply that says what it asks, whatever its state *)
Definition answers {A} (k : call J R A) := forall s, snd k (snd (serve s (fst k))) <> None.

Theorem reply_of_answers : forall {_ : Roundtrip R} {A} (k : call J R A), answers k ->
  forall s c n, reply_of k c n (write replied (c, (n, snd (serve s (fst k))))) <> None.
Proof. intros RR A k K s c n; unfold reply_of; rewrite reply_to_replied; apply K. Qed.

(* What answer does with what is delivered is what run does with the envelopes in it: Net.once holds of it *)
Fixpoint answer_all (sv : server) (vs : list json) : server :=
  match vs with nil => sv | v :: vs => answer_all (fst (answer sv v)) vs end.

Fixpoint envelopes (vs : list json) : list (PrimString.string * nat * J) :=
  match vs with
  | nil => nil
  | v :: vs => match read envelope v with Some (c, (n, j)) => (c, n, j) :: envelopes vs | None => envelopes vs end
  end.

(* What a client sends: the envelopes as JSON. What the server reads in them is the envelopes, so what holds of those
   (Net.served_once) holds of what the server is sent *)
Definition asks (ds : list (PrimString.string * nat * J)) : list json :=
  ListDef.map (fun e => let '(c, n, j) := e in ask c n j) ds.

Theorem envelopes_asks : forall {_ : Roundtrip J} ds, envelopes (asks ds) = ds.
Proof.
  intros RJ ds; induction ds as [| [[c n] j] ds IH]; [reflexivity |].
  change (match read envelope (ask c n j) with
          | Some (c, (n, j)) => (c, n, j) :: envelopes (asks ds)
          | None => envelopes (asks ds)
          end = (c, n, j) :: ds).
  rewrite read_ask, IH; reflexivity.
Qed.

Theorem answer_all_run : forall sv vs, answer_all sv vs = run PrimString.eqb serve sv (envelopes vs).
Proof.
  intros sv vs; revert sv; induction vs as [| v vs IH]; intros sv; [reflexivity |].
  change (answer_all sv (v :: vs)) with (answer_all (fst (answer sv v)) vs).
  change (envelopes (v :: vs))
    with (match read envelope v with Some (c, (n, j)) => (c, n, j) :: envelopes vs | None => envelopes vs end).
  unfold answer; destruct (read envelope v) as [[c [n j]] |]; [| destruct (read query_envelope v); apply IH].
  destruct (receive PrimString.eqb serve sv c n j) as [sv' r] eqn:E; cbn [fst run]; rewrite IH, E; reflexivity.
Qed.

End Json.

(* Extracted, a number is an OCaml int (Z too, by ExtrOcamlZInt), a float an OCaml float, text a string, and json
   uuu.net's *)
Extract Inductive nat => int [ "0" "Stdlib.Int.succ" ] "(fun fO fS n -> if n = 0 then fO () else fS (n - 1))".
Extract Constant PrimString.string => "Stdlib.String.t".
Extract Constant PrimFloat.float => "Stdlib.Float.t".
Extract Inlined Constant PrimString.eqb => "Stdlib.String.equal".
Extract Inlined Constant float_of_Z => "Stdlib.Float.of_int".
Extract Inductive answered => "Uuu_net.answered" [ "Uuu_net.Replied" "Uuu_net.Outdated" "Uuu_net.Unreadable" ].
Extract Inductive json =>
  "Uuu_net.json" [ "Uuu_net.Null" "Uuu_net.Bool" "Uuu_net.Int" "Uuu_net.Float" "Uuu_net.Text" "Uuu_net.List" "Uuu_net.Object" ].

(* ===== deriving schemas =====
   derive_json makes the schema of an app's type from its definition: a type with one constructor is an object of its
   arguments ({"id": ..., "email": ...}, by their names), and one with more is a variant: a constructor without
   arguments is its name ("Load"), one with arguments an object of its name and its arguments ({"Send": {"note": ...}}).
   A single argument without a name (Account : account -> reply) is written as itself ({"Account": {"id": ...}}).
   A named argument of type option T may be left out: None is not written, and one left out or null is read as None.
   The schema of each argument is found by its type (Json). A constructor or a field may be given another name
   (Weather_block as "weather"). Use it as
     #[export] Instance job_json : Json job := ltac2:(derive_json).
     #[export] Instance block_json : Json block := ltac2:(derive_json Weather_block as "weather", Test_block as "test"). *)

From Ltac2 Require Import Ltac2 Pstring.

Ltac2 text_of (s : string) : constr :=
  Constr.Unsafe.make (Constr.Unsafe.String (Option.get (Pstring.of_string s))).

(* The names and types of a constructor's arguments *)
Ltac2 rec arguments (t : constr) :=
  match Constr.Unsafe.kind t with
  | Constr.Unsafe.Prod b body => (Option.map Ident.to_string (Constr.Binder.name b), Constr.Binder.type b) :: arguments body
  | _ => []
  end.

(* The JSON name of a constructor or a field: its own, or the one given for it *)
Ltac2 name_in (names : (ident * constr) list) (n : string) : constr :=
  match List.find_opt (fun (i, _) => String.equal (Ident.to_string i) n) names with
  | Some (_, t) => t
  | None => text_of n
  end.

(* A field of type option T may be left out (optional) *)
Ltac2 rec fields_of (name : string -> constr) (l : (string * constr) list) :=
  match l with
  | [] => Control.throw (Invalid_argument None)
  | [(n, ty)] =>
      let n := name n in
      lazy_match! ty with
      | option ?t => constr:(@optional_last $t $n (@json_schema $t _))
      | _ => constr:(@last_field $ty $n (@json_schema $ty _))
      end
  | (n, ty) :: l =>
      let n := name n in
      let rest := fields_of name l in
      lazy_match! ty with
      | option ?t => constr:(optional $n (@json_schema $t _) $rest)
      | _ => constr:(field $n (@json_schema $ty _) $rest)
      end
  end.

(* What a constructor's arguments are written as: one without a name as itself, and named ones as an object *)
Ltac2 payload (name : string -> constr) (a : (string option * constr) list) : constr :=
  match a with
  | [(None, ty)] => constr:(@json_schema $ty _)
  | _ =>
      let named (n, ty) :=
        match n with
        | Some n => (n, ty)
        | None => Control.throw (Invalid_argument (Some (Message.of_string "derive_json: name the arguments")))
        end in
      let f := fields_of name (List.map named a) in constr:(record $f)
  end.

(* The k arguments of a constructor packed in pairs, as fields_of reads them *)
Ltac2 rec unpack (p : constr) (k : int) :=
  if Int.le k 1 then [p] else constr:(fst $p) :: unpack constr:(snd $p) (Int.sub k 1).

Ltac2 rec pack (l : constr list) :=
  match l with [] => Control.throw (Invalid_argument None) | [x] => x | x :: l => let r := pack l in constr:(($x, $r)) end.

Ltac2 last_hyps (k : int) :=
  let hs := List.map (fun (h, _, _) => Control.hyp h) (Control.hyps ()) in
  List.skipn (Int.sub (List.length hs) k) hs.

(* intro j; destruct j, then tacs on the goals of the constructors, in order *)
Ltac2 by_constructor (tacs : (unit -> unit) list) := intro j; destruct j; Control.dispatch tacs.

Ltac2 derive (names : (ident * constr) list) :=
  let x := match! goal with [ |- Json ?x ] => x end in
  let ind := match Constr.Unsafe.kind x with Constr.Unsafe.Ind i _ => i | _ => Control.throw Not_found end in
  let data := Ind.data ind in
  let info := List.init (Ind.nconstructors data) (fun i =>
    let r := Std.ConstructRef (Ind.get_constructor data i) in
    let c := Env.instantiate r in
    (Ident.to_string (List.last (Env.path r)), c, arguments (Constr.type c))) in
  (* Each name given is of a constructor or a field *)
  let own := List.flat_map (fun (n, _, a) => n :: List.map_filter (fun (n, _) => n) a) info in
  List.iter (fun (i, _) =>
    if List.exist (String.equal (Ident.to_string i)) own then ()
    else Control.throw (Invalid_argument (Some (Message.concat (Message.of_string "derive_json: no constructor or field ")
                                                   (Message.of_ident i))))) names;
  let name := name_in names in
  (* From the packed arguments to the constructor *)
  let make c k () :=
    intro p; let t := Constr.Unsafe.make (Constr.Unsafe.App c (Array.of_list (unpack (Control.hyp @p) k))) in exact $t in
  (* The arguments of the constructor of the goal, packed *)
  let packed k := let t := pack (last_hyps k) in t in
  match info with
  | [(_, c, a)] =>
      Control.refine (fun () => let p := payload name a in open_constr:(map_schema $p _ _));
      Control.dispatch
        [make c (List.length a); (fun () => by_constructor [fun () => let t := packed (List.length a) in exact $t])]
  | _ =>
      let case (n, c, a) :=
        let n := name n in
        match a with
        | [] => open_constr:(constant $n $c _)
        | _ => let p := payload name a in open_constr:(with_data $n $p _ _)
        end in
      Control.refine (fun () =>
        let cs := List.fold_right (fun c l => open_constr:($c :: $l)) (List.map case info) open_constr:(nil) in
        open_constr:(variant $cs));
      Control.dispatch (List.flatten (List.mapi (fun i (_, c, a) =>
        let only yes no := fun () =>
          by_constructor (List.mapi (fun i' e => if Int.equal i i' then yes e else no) info) in
        match a with
        | [] => [only (fun _ () => exact true) (fun () => exact false)]
        | _ =>
            [make c (List.length a);
             only (fun (_, _, a) () => let t := packed (List.length a) in exact (Some $t)) (fun () => exact None)]
        end) info))
  end.

Ltac2 Notation "derive_json" names(list0(seq(ident, "as", constr(pstring)), ",")) := derive names.

(* derive_roundtrip proves Roundtrip of a type whose schema derive_json made: by computing on each constructor, with
   Roundtrip of the types of its arguments. Use it as
     #[export] Instance job_roundtrip : Roundtrip job.
     Proof. derive_roundtrip. Qed. *)
Ltac derive_roundtrip :=
  let x := fresh "x" in
  intros x; destruct x; repeat match goal with o : option _ |- _ => destruct o end;
  unfold json_schema at 1 2; cbn -[json_schema]; repeat (rewrite roundtrip; cbn -[json_schema]); reflexivity.
