package examples

import language.experimental.captureChecking
import ownership.*

/* Rust:
 *   let x = 10; let y = x;                 // Copy
 *   let s1 = String::from("hello");
 *   let s2 = s1;                           // move
 *   let s3 = s2.clone();                   // deep copy
 */
@main def moveClone(): Unit =
  // 1. STACK: fixed size, plain value. Assigning copies it; both stay valid.
  val x = 10
  val y = x
  println(s"Stack values: x = $x, y = $y")

  Region: r => // the scope that owns the heap values below (Rust: main's frame)
    // 2. HEAP: dynamically sized, owned by `s1` (malloc'd, freed when `r` ends).
    val s1 = r.string("hello")

    // MOVE: ownership transfers from `s1` to `s2`; `s1` is invalidated.
    val s2 = s1.move()
    // println(s1.asString) // Rust rejects this at compile time; here it panics at run time:
    try println(s1.asString)
    catch
      case e: OwnershipError =>
        println(s"Use of s1 after move -> ${e.getMessage}")
    println(s"Heap value: s2 = ${s2.asString}")

    // CLONE: explicitly deep-copies the heap data into a new buffer.
    val s3 = s2.cloneVec()
    println(s"Cloned values: s2 = ${s2.asString}, s3 = ${s3.asString}")
    println(s"Live heap allocations: ${Alloc.live}") // s2 and s3: two buffers

  // `r` ended: s3 and s2 are freed, newest first. No double free for the moved s1.
  println(s"Live heap allocations after scope: ${Alloc.live}")
