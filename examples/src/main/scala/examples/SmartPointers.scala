package examples

import language.experimental.captureChecking
import ownership.*

/* Rust:
 *   let boxed_num = Box::new(42);
 *   let shared_data = Rc::new(String::from("Shared config"));
 *   let owner_a = Rc::clone(&shared_data);
 *   let owner_b = Rc::clone(&shared_data);
 */
@main def smartPointers(): Unit =
  Region: r =>
    // Box<T>: single owner for heap-allocated data.
    val boxedNum = r.box(42)
    println(s"Boxed value: ${boxedNum.get}")

    // Rc<T>: reference-counted pointer allowing multiple owners (single-threaded).
    val sharedData = r.rcString("Shared config")
    val ownerA = sharedData
      .cloneRc() // Rc::clone(&shared_data): increments the count, no copy
    val ownerB = sharedData.cloneRc()

    println(
      s"Owners: ${ownerA.asString}, ${ownerB.asString} (Count: ${sharedData.strongCount})"
    )
    println(
      s"Live heap allocations: ${Alloc.live}"
    ) // box + Rc slot + string bytes
  // Scope ends: each handle drops, the last one frees the string; then the box is freed.
  println(s"Live heap allocations after scope: ${Alloc.live}")
