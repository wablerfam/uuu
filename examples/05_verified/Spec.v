(* The specification of a shopping cart and its checkout, proved here and extracted to OCaml (spec.ml), which the
   app runs as is (Uuu.step_atom). Uuu.v, from uuu, has uuu's screen rules and the list lemmas *)

From Corelib Require Import Extraction ExtrOcamlBasic.
Require Import Uuu.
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

(* What step asks the outside world to do: charge the items. How it ended comes back as Paid or Declined *)
Inductive job := Charge (items : list I).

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

(* The next state, and the jobs to do *)
Definition step (s : state) (c : cmd) : state * list job :=
  match c with
  | Add i =>
      (if paying s then s
       else {| cart := cart s ++ i :: nil; paying := false; orders := orders s; declined := None |}, nil)
  | Remove n =>
      (if paying s then s
       else {| cart := remove_nth n (cart s); paying := false; orders := orders s; declined := None |}, nil)
  | Checkout =>
      if can_checkout s then
        ({| cart := cart s; paying := true; orders := orders s; declined := None |}, Charge (cart s) :: nil)
      else (s, nil)
  | Paid r =>
      (if paying s then
         {| cart := nil; paying := false; orders := orders s ++ (cart s, r) :: nil; declined := None |}
       else s, nil)
  | Declined e =>
      (if paying s then {| cart := cart s; paying := false; orders := orders s; declined := Some e |} else s, nil)
  end.

(* ===== what is proved ===== *)

(* Only a checkout that is accepted charges, and it charges exactly the cart shown, once: it starts paying, and
   pressing pay again while paying changes nothing (checkout_once) *)
Theorem charged_once :
  forall s c,
  snd (step s c) = nil \/
  (c = Checkout /\ can_checkout s = true /\ snd (step s c) = Charge (cart s) :: nil /\ paying (fst (step s c)) = true).
Proof.
  intros s c; unfold step; destruct c; auto.
  destruct (can_checkout s) eqn:H; [right; repeat split; auto | auto].
Qed.

Theorem checkout_once : forall s, paying s = true -> step s Checkout = (s, nil).
Proof. intros s H; unfold step, can_checkout; rewrite H; reflexivity. Qed.

(* While paying, the cart cannot change, so what is charged is what was shown *)
Theorem cart_frozen :
  forall s i n, paying s = true -> step s (Add i) = (s, nil) /\ step s (Remove n) = (s, nil).
Proof. intros s i n H; unfold step; rewrite H; split; reflexivity. Qed.

(* An empty cart is never charged *)
Theorem empty_not_charged : forall s, cart s = nil -> step s Checkout = (s, nil).
Proof. intros s H; unfold step, can_checkout; rewrite H; destruct (paying s); reflexivity. Qed.

(* Paying never starts with an empty cart, in any state the shop atom holds (Uuu.reachable) *)
Definition inv (s : state) : Prop := paying s = true -> cart s <> nil.

Lemma inv_step : forall s c, inv s -> inv (fst (step s c)).
Proof.
  intros [ca p o d] c H; unfold inv, step, can_checkout in *; destruct c; destruct p; simpl in *;
    try discriminate; auto.
  destruct ca; simpl; [discriminate | intros _ Hnil; discriminate].
Qed.

Theorem inv_reachable : forall s, reachable init step s -> inv s.
Proof. apply invariant; [unfold inv; simpl; discriminate | exact inv_step]. Qed.

(* A payment that succeeds records the cart that was being paid, with its receipt, and empties the cart *)
Theorem paid_records :
  forall s r, paying s = true ->
  orders (fst (step s (Paid r))) = orders s ++ (cart s, r) :: nil /\ cart (fst (step s (Paid r))) = nil.
Proof. intros s r H; unfold step; rewrite H; split; reflexivity. Qed.

(* A payment that fails keeps the cart, so it can be paid again *)
Theorem declined_keeps :
  forall s e, paying s = true ->
  cart (fst (step s (Declined e))) = cart s /\ orders (fst (step s (Declined e))) = orders s.
Proof. intros s e H; unfold step; rewrite H; split; reflexivity. Qed.

(* Orders are never lost or changed: each order stays the same row of the list (Uuu.kept, the rows drawn with
   El.indexed), and new ones only come at the end *)
Theorem orders_kept : forall s c, kept eq (orders s) (orders (fst (step s c))).
Proof.
  intros s c; unfold step.
  destruct c; [destruct (paying s) | destruct (paying s) | destruct (can_checkout s) | destruct (paying s)
    | destruct (paying s)];
    simpl; solve [apply (kept_refl eq (fun r => eq_refl)) | apply (kept_app eq (fun r => eq_refl))].
Qed.

End Shop.

(* A job with one constructor (Charge) is extracted as that constructor *)
Set Extraction KeepSingleton.

(* nat (the position in Remove) becomes OCaml's int. This mapping is trusted, not proved (a negative int removes
   nothing) *)
Extract Inductive nat => int [ "0" "Stdlib.Int.succ" ] "(fun fO fS n -> if n = 0 then fO () else fS (n - 1))".

Extraction "spec.ml" init can_checkout step.
