(* The specification of a shopping cart and its checkout, proved here and extracted to OCaml (spec.ml), which the
   app runs as is *)

From Corelib Require Import Extraction ExtrOcamlBasic.
Local Open Scope list_scope.

Section Shop.

(* What an item is, what a payment gives back (a receipt), and why a payment failed: the app decides *)
Context {I R E : Type}.

Record state := {
  cart : list I;
  paying : bool;
  orders : list (list I * R);  (* the paid carts, oldest first *)
  declined : option E;  (* why the last payment failed *)
}.

(* What the user does (Add, Remove, Checkout) and what the payment API answers (Paid, Declined) *)
Inductive cmd := Add (i : I) | Remove (n : nat) | Checkout | Paid (r : R) | Declined (e : E).

Definition init := {| cart := nil; paying := false; orders := nil; declined := None |}.

(* Whether the cart can be paid now (for the button) *)
Definition can_checkout (s : state) :=
  andb (negb (paying s)) (match cart s with nil => false | _ => true end).

Fixpoint remove_nth (n : nat) (l : list I) :=
  match l, n with
  | nil, _ => nil
  | _ :: l, O => l
  | x :: l, S n => x :: remove_nth n l
  end.

Definition step (s : state) (c : cmd) : state :=
  match c with
  | Add i =>
      if paying s then s
      else {| cart := cart s ++ i :: nil; paying := false; orders := orders s; declined := None |}
  | Remove n =>
      if paying s then s
      else {| cart := remove_nth n (cart s); paying := false; orders := orders s; declined := None |}
  | Checkout =>
      if can_checkout s then {| cart := cart s; paying := true; orders := orders s; declined := None |}
      else s
  | Paid r =>
      if paying s then
        {| cart := nil; paying := false; orders := orders s ++ (cart s, r) :: nil; declined := None |}
      else s
  | Declined e =>
      if paying s then {| cart := cart s; paying := false; orders := orders s; declined := Some e |}
      else s
  end.

Fixpoint run (s : state) (cs : list cmd) : state :=
  match cs with nil => s | c :: cs => run (step s c) cs end.

(* ===== what is proved ===== *)

(* Pressing pay again while paying changes nothing, so a cart is never charged twice *)
Theorem checkout_once : forall s, paying s = true -> step s Checkout = s.
Proof. intros s H; unfold step, can_checkout; rewrite H; reflexivity. Qed.

(* While paying, the cart cannot change, so what is charged is what was shown *)
Theorem cart_frozen :
  forall s i n, paying s = true -> step s (Add i) = s /\ step s (Remove n) = s.
Proof. intros s i n H; unfold step; rewrite H; split; reflexivity. Qed.

(* An empty cart is never charged *)
Theorem empty_not_charged : forall s, cart s = nil -> step s Checkout = s.
Proof. intros s H; unfold step, can_checkout; rewrite H; destruct (paying s); reflexivity. Qed.

(* Paying never starts with an empty cart, whatever happens *)
Definition inv (s : state) : Prop := paying s = true -> cart s <> nil.

Theorem inv_step : forall s c, inv s -> inv (step s c).
Proof.
  intros [ca p o d] c H; unfold inv, step, can_checkout in *; destruct c; destruct p; simpl in *;
    try discriminate; auto.
  destruct ca; simpl; [discriminate | intros _ Hnil; discriminate].
Qed.

Theorem inv_run : forall cs, inv (run init cs).
Proof.
  assert (forall cs s, inv s -> inv (run s cs)) as H.
  { induction cs as [| c cs IH]; intros s Hs; simpl; auto using inv_step. }
  intros cs; apply H; unfold inv; simpl; discriminate.
Qed.

(* A payment that succeeds records the cart that was being paid, with its receipt, and empties the cart *)
Theorem paid_records :
  forall s r, paying s = true ->
  orders (step s (Paid r)) = orders s ++ (cart s, r) :: nil /\ cart (step s (Paid r)) = nil.
Proof. intros s r H; unfold step; rewrite H; split; reflexivity. Qed.

(* A payment that fails keeps the cart, so it can be paid again *)
Theorem declined_keeps :
  forall s e, paying s = true ->
  cart (step s (Declined e)) = cart s /\ orders (step s (Declined e)) = orders s.
Proof. intros s e H; unfold step; rewrite H; split; reflexivity. Qed.

Lemma app_nil_end : forall (l : list (list I * R)), l = l ++ nil.
Proof. induction l as [| x l IH]; simpl; [reflexivity | rewrite <- IH; reflexivity]. Qed.

(* Orders are never lost or changed: each step only adds to the end *)
Theorem orders_kept : forall s c, exists l, orders (step s c) = orders s ++ l.
Proof.
  intros s c; unfold step.
  destruct c; [destruct (paying s) | destruct (paying s) | destruct (can_checkout s) | destruct (paying s)
    | destruct (paying s)];
    simpl; solve [exists nil; apply app_nil_end | eexists; reflexivity].
Qed.

End Shop.

(* nat (the position in Remove) becomes OCaml's int. This mapping is trusted, not proved (a negative int removes
   nothing) *)
Extract Inductive nat => int [ "0" "Stdlib.Int.succ" ] "(fun fO fS n -> if n = 0 then fO () else fS (n - 1))".

Extraction "spec.ml" init can_checkout step.
