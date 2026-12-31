(* The outbox of rocq/Net.v's clients, extracted to net_outbox.ml for Uuu_net.call. The file is kept in the repository
   (promoted), so uuu.net builds without rocq *)

From Corelib Require Import Extraction ExtrOcamlBasic.
Require Import Net.

Extraction "net_outbox.ml" push oldest pop.
