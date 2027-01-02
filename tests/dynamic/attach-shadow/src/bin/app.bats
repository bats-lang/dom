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

(* Writes, in one flush, what an app does to fill a slot of a shadow root
   (keyword: attach-shadow): the host gets a root and a child of the host is named
   for a slot of it. check.mjs prints the
   bytes of the flush *)
implement main0 () = let
  val doc = $D.open_document($A.text_lit("bats-root"), 9)
  val @(fh, bh) = $A.freeze<byte>(bytes("host"))
  val @(fr, br) = $A.freeze<byte>(bytes("shadow"))
  val @(fc, bc) = $A.freeze<byte>(bytes("child"))
  val @(fv, bv) = $A.freeze<byte>(bytes("main"))
  val () = $D.attach_shadow(doc, bh, 4, br, 6)
  val () = $D.set_slot(doc, bc, 5, bv, 0, 4)
  val () = $A.drop<byte>(fh, bh)
  val () = $A.free<byte>($A.thaw<byte>(fh))
  val () = $A.drop<byte>(fr, br)
  val () = $A.free<byte>($A.thaw<byte>(fr))
  val () = $A.drop<byte>(fc, bc)
  val () = $A.free<byte>($A.thaw<byte>(fc))
  val () = $A.drop<byte>(fv, bv)
  val () = $A.free<byte>($A.thaw<byte>(fv))
  val () = $D.destroy(doc)
in end
