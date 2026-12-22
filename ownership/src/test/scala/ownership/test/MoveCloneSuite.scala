package ownership.test

import language.experimental.captureChecking

import ownership.*

/* Rust:
 *   let x = 10; let y = x;                 // Copy
 *   let s1 = String::from("hello");
 *   let s2 = s1;                           // move
 *   let s3 = s2.clone();                   // deep copy
 */
class MoveCloneSuite extends munit.FunSuite:

  test("stack values are copied: both stay valid"):
    val x = 10
    val y = x
    assertEquals(x, 10)
    assertEquals(y, 10)

  test(
    "move invalidates the source, clone deep-copies, scope end frees both buffers"
  ):
    val base = Alloc.live
    Region:
      r => // the scope that owns the heap values below (Rust: main's frame)
        // HEAP: owned by `s1` (malloc'd, freed when `r` ends).
        val s1 = r.string("hello")

        // MOVE: ownership transfers from `s1` to `s2`; `s1` is invalidated.
        val s2 = s1.move()
        // Rust rejects `s1` use at compile time; here it panics at run time.
        intercept[OwnershipError](s1.asString)
        assertEquals(s2.asString, "hello")

        // CLONE: explicitly deep-copies the heap data into a new buffer.
        val s3 = s2.cloneVec()
        assertEquals(s2.asString, "hello")
        assertEquals(s3.asString, "hello")
        assertEquals(Alloc.live - base, 2) // s2 and s3: two buffers

    // `r` ended: s3 and s2 are freed, newest first. No double free for the moved s1.
    assertEquals(Alloc.live, base)
