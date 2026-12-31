(* The guestbook's API: post notes, and load them.

   A request is a POST (06: to /06_net/api, examples/serve.ml) of a job in an envelope, and its reply comes back in
   one. Posting a note, then loading:
     {"client": "c1", "seq": 1, "job": {"Send": {"note": "hello"}}}
       -> 200 {"client": "c1", "seq": 1, "reply": [{"no": 1, "note": "hello"}]}
     {"query": "Load"}
       -> 200 {"reply": [{"no": 1, "note": "hello"}]}
   The jobs are job, the replies reply, and what the server does serve, below. As JSON each is what its definition says
   (Net.derive_json): a constructor without arguments is its name, one with arguments an object of its name and its
   arguments by their names, and a record an object of its fields.

   Load only reads, so it is sent as a query, without a name or a number, at any time. A client sending other jobs
   - takes a name (client), new each time it starts (06: crypto.randomUUID, one for each page),
   - numbers its jobs from 1 (seq), and sends the next only after the reply to the one before,
   - sends an envelope again, unchanged, until its reply comes: however often it arrives, the job is done once.
   Errors are problems (RFC 9457): 400 when the body is not an envelope with a job nor a query of Load, and 409 when the client has sent a
   newer job (it did not wait for the reply).

   Proved: whatever the network does (loses a request or a reply, delivers one again later, or after newer ones), each
   note sent is kept once, numbered in the order they first came (posted_once, of any clients that keep the rules
   above), and a browser sending as uuu.net does keeps them (browser_posted_once). The server runs Net.answer with
   serve, extracted to spec.ml *)

From Corelib Require Import Extraction ExtrOcamlBasic.
From Corelib Require PrimString.
Import (notations) PrimString.
From Stdlib Require Import List Arith.
Require Import Net.
Local Open Scope list_scope.

(* ===== jobs and replies ===== *)

(* Load the notes, or send a note: "Load", or {"Send": {"note": "hello"}} *)
Inductive job := Load | Send (note : PrimString.string).

#[export] Instance job_json : Json job := ltac2:(derive_json).

(* It reads back what it writes, so the server reads the job the client sends *)
#[export] Instance job_roundtrip : Roundtrip job.
Proof. derive_roundtrip. Qed.

(* A note the server keeps, numbered from 1: {"no": 1, "note": "hello"} *)
Record entry := { no : nat; note : PrimString.string }.

#[export] Instance entry_json : Json entry := ltac2:(derive_json).

#[export] Instance entry_roundtrip : Roundtrip entry.
Proof. derive_roundtrip. Qed.

(* Both reply with all the notes, oldest first: [{"no": 1, "note": "hello"}, ...] *)
Definition reply := list entry.

(* The calls: each job, and the notes of its reply *)
Definition load : call job reply (list entry) := (Load, Some).
Definition post (n : PrimString.string) : call job reply (list entry) := (Send n, Some).

(* ===== the server ===== *)

(* Sending a note twice would keep it twice: the envelopes keep that from happening *)
Definition serve (store : list entry) (j : job) : list entry * reply :=
  match j with
  | Load => (store, store)
  | Send n => let store := store ++ {| no := S (length store); note := n |} :: nil in (store, store)
  end.

(* Load only reads: it may be sent as a query *)
Definition reads (j : job) : bool := match j with Load => true | Send _ => false end.

Theorem load_only_reads : only_reads serve reads.
Proof. intros s [|n] T; [reflexivity | discriminate]. Qed.

(* Each call gets the notes *)
Theorem load_answers : answers serve load.
Proof. intros s; discriminate. Qed.

Theorem post_answers : forall n, answers serve (post n).
Proof. intros n s; discriminate. Qed.

(* The notes of the jobs, and those numbered from S k *)
Fixpoint sent (js : list job) : list PrimString.string :=
  match js with nil => nil | Load :: js => sent js | Send n :: js => n :: sent js end.

Fixpoint numbered (k : nat) (ns : list PrimString.string) : list entry :=
  match ns with nil => nil | n :: ns => {| no := S k; note := n |} :: numbered (S k) ns end.

Lemma apply_sent : forall store js, apply serve store js = store ++ numbered (length store) (sent js).
Proof.
  intros store js; revert store; induction js as [| [| n] js IH]; intros store; simpl.
  - rewrite app_nil_r; reflexivity.
  - apply IH.
  - rewrite IH, <- app_assoc, length_app, Nat.add_comm; reflexivity.
Qed.

(* Whatever the server is sent, in whatever order and however often, it keeps the note of each envelope once, in the
   order they first came, when each client sends one job at a time *)
Theorem posted_once : forall store vs,
  in_order PrimString.eqb nil (envelopes (J := job) vs) = true ->
  state (answer_all serve reads (start store) vs) =
  store ++ numbered (length store) (sent (firsts PrimString.eqb nil (envelopes (J := job) vs))).
Proof.
  intros store vs O; rewrite answer_all_run, (each_once PrimString.eqb eqb_eq); [apply apply_sent | exact O].
Qed.

(* A browser (Net.v's clients) sends its jobs so: whatever the network does and however often its page is opened
   again, each note it posts is kept once, numbered in the order they first came *)
Corollary browser_posted_once : forall store c (es : list (@event PrimString.string job)),
  let ds := delivered (go PrimString.eqb (begin c) es) in
  state (answer_all serve reads (start store) (asks ds)) =
  store ++ numbered (length store) (sent (firsts PrimString.eqb nil ds)).
Proof.
  intros store c es ds; rewrite posted_once, envelopes_asks; [reflexivity |].
  rewrite envelopes_asks; apply in_order_go; exact eqb_refl.
Qed.

(* What the client and the server run (uuu.net) *)
Definition rpc_ask := ask (J := job).
Definition rpc_reply_to := reply_to (R := reply).
Definition rpc_query := query (J := job) reads.
Definition rpc_queried := queried (R := reply).
Definition rpc_answer := answer serve reads.
Definition rpc_envelopes := envelopes (J := job).
