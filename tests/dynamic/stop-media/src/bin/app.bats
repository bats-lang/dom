#target wasm binary
#include "share/atspre_staload.hats"
#use array as A
#use wasm.bats-packages.dev/dom as D

(* s's bytes in a fresh array of exactly its length *)
fn bytes {n:pos | n < 256} (s: string n): [l:agz] $A.arr(byte, l, n) = let
  val n = g1u2i(string1_length(s))
  val a = $A.alloc<byte>(n)
  val () = $A.write_text(a, 0, $A.text_lit(s), n)
in a end

(* Writes, in one flush, the stops an app makes before it revokes its
   media URLs (keyword: stop-media): the media of page stopped, then its
   children removed, then the media of turn-copy stopped. check.mjs
   prints the bytes of the flush *)
implement main0 () = let
  val doc = $D.open_document($A.text_lit("bats-root"), 9)
  val @(fp, bp) = $A.freeze<byte>(bytes("page"))
  val @(ft, bt) = $A.freeze<byte>(bytes("turn-copy"))
  val () = $D.stop_media(doc, bp, 4)
  val () = $D.remove_children(doc, bp, 4)
  val () = $D.stop_media(doc, bt, 9)
  val () = $A.drop<byte>(fp, bp)
  val () = $A.free<byte>($A.thaw<byte>(fp))
  val () = $A.drop<byte>(ft, bt)
  val () = $A.free<byte>($A.thaw<byte>(ft))
  val () = $D.destroy(doc)
in end
