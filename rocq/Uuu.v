(* The rules of uuu's screen, for specifications proved in Rocq. An app's Spec.v requires this, says what it draws in
   these terms, and proves the screen it wants on top of them. That uuu draws by these rules is checked by uuu's own tests,
   not proved here.
   - El.key: on redraw, an element with a key that was on the previous screen stays (it is not recreated) if it has the
     same tag and the same parent; El.indexed keys row i with i
   - El.suspense: while an atom read inside is still computing it shows its fallback, and once the atom has a value,
     its content; when an atom it read changes, it reads again (Uuu.option_atom waits while a
     query of the specification is None, so show below is that query)
   - the ~error of El.suspense: once it shows an error it stays so until recreated, so an expected failure is better
     returned as a value than raised
   - Uuu.step_atom ~init:(init, jobs): its state starts at init and changes only by step (a command from the user, or
     the command perform made of a job's result, of the first jobs too), so every state it holds is reachable
   Only Corelib is used, so the list lemmas are proved here and apps can use them *)

Local Open Scope list_scope.

(* ===== Lists ===== *)

Fixpoint nth {X : Type} (l : list X) (i : nat) : option X :=
  match l, i with
  | nil, _ => None
  | x :: _, O => Some x
  | _ :: l, S i => nth l i
  end.

Lemma app_nil_end : forall {X} (l : list X), l ++ nil = l.
Proof. induction l as [| x l IH]; simpl; [reflexivity | rewrite IH; reflexivity]. Qed.

Lemma nth_app : forall {X} (l m : list X) i v, nth l i = Some v -> nth (l ++ m) i = Some v.
Proof. induction l as [| y l IH]; intros m [| i] v H; simpl in *; try discriminate; auto. Qed.

Lemma nth_length : forall {X} (l m : list X) y, nth (l ++ y :: m) (length l) = Some y.
Proof. induction l as [| x l IH]; intros m y; simpl; auto. Qed.

(* Row i of a list with one more at the end is row i of the list, or the new last one *)
Lemma nth_end :
  forall {X} (l : list X) y i v, nth (l ++ y :: nil) i = Some v -> nth l i = Some v \/ (v = y /\ i = length l).
Proof.
  induction l as [| x l IH]; intros y [| i] v H; simpl in *.
  - right; split; congruence.
  - destruct i; discriminate.
  - left; exact H.
  - destruct (IH y i v H) as [Hl | [Hv Hi]]; [left; exact Hl | right; split; [exact Hv | rewrite Hi; reflexivity]].
Qed.

(* ===== El.key ===== *)

Section Keys.

(* What a row shows *)
Context {R : Type}.

(* A screen is its rows in order, row i drawn with El.key i. kept grows old new: every row of old is still row i of new,
   so uuu keeps its element (if its tag and parent are the same); grows says how a row may change and still be that element (its content is patched) *)
Definition kept (grows : R -> R -> Prop) (old new : list R) : Prop :=
  forall i r, nth old i = Some r -> exists r', nth new i = Some r' /\ grows r r'.

Variable grows : R -> R -> Prop.
Hypothesis grows_refl : forall r, grows r r.

(* Nothing changed *)
Lemma kept_refl : forall l, kept grows l l.
Proof. intros l i r H; exists r; auto. Qed.

(* Rows added at the end *)
Lemma kept_app : forall l m, kept grows l (l ++ m).
Proof. intros l m i r H; exists r; split; [apply nth_app; exact H | apply grows_refl]. Qed.

(* The last row changed (as grows allows), and rows may be added after it *)
Lemma kept_last : forall l r r' m, grows r r' -> kept grows (l ++ r :: nil) (l ++ r' :: m).
Proof.
  intros l r r' m Hg i x H.
  destruct (nth_end l r i x H) as [Hl | [-> ->]].
  - exists x; split; [apply nth_app; exact Hl | apply grows_refl].
  - exists r'; split; [apply nth_length | exact Hg].
Qed.

End Keys.

(* ===== El.suspense ===== *)

Section Suspense.

(* The app's state, and what a suspense shows *)
Context {S A : Type}.

(* show s is what a suspense reads in state s: None while it waits (it shows its fallback), Some a once it shows a.
   no_fallback_again inv next show: going from a state where inv holds to a next one, a suspense that shows a keeps
   showing a, so it never falls back to its fallback (and its content is not replaced) *)
Definition no_fallback_again (inv : S -> Prop) (next : S -> S -> Prop) (show : S -> option A) : Prop :=
  forall s s' a, inv s -> next s s' -> show s = Some a -> show s' = Some a.

End Suspense.

(* ===== Uuu.step_atom ===== *)

Section Steps.

(* The state, the commands, and the jobs step asks for *)
Context {S C J : Type}.

(* The states a Uuu.step_atom ~init:(init, jobs) ~step can hold (the first jobs end in commands too). A job's result comes back as a command too, and could be any command,
   so these are the states some sequence of commands leads to *)
Inductive reachable (init : S) (step : S -> C -> S * list J) : S -> Prop :=
  | reachable_init : reachable init step init
  | reachable_step : forall s c, reachable init step s -> reachable init step (fst (step s c)).

(* An invariant that holds at init and that step keeps holds in every state the atom holds (so on the screen) *)
Theorem invariant :
  forall init step (inv : S -> Prop),
  inv init -> (forall s c, inv s -> inv (fst (step s c))) -> forall s, reachable init step s -> inv s.
Proof. intros init step inv H0 Hs s Hr; induction Hr; auto. Qed.

End Steps.
