package ownership.test

import language.experimental.captureChecking

import ownership.*

/* Rust:
 *   let boxed_num = Box::new(42);
 *   let shared_data = Rc::new(String::from("Shared config"));
 *   let owner_a = Rc::clone(&shared_data);
 *   let owner_b = Rc::clone(&shared_data);
 */
class SmartPointersSuite extends munit.FunSuite:

  test("Box and Rc: shared owners, freed at scope end"):
    val base = Alloc.live
    Region: r =>
      // Box<T>: single owner for heap-allocated data.
      val boxedNum = r.box(42)
      assertEquals(boxedNum.get, 42)

      // Rc<T>: reference-counted pointer allowing multiple owners (single-threaded).
      val sharedData = r.rcString("Shared config")
      val ownerA = sharedData
        .cloneRc() // Rc::clone(&shared_data): increments the count, no copy
      val ownerB = sharedData.cloneRc()

      assertEquals(ownerA.asString, "Shared config")
      assertEquals(ownerB.asString, "Shared config")
      assertEquals(sharedData.strongCount, 3)
      assertEquals(Alloc.live - base, 3) // box + Rc slot + string bytes
    // Scope ends: each handle drops, the last one frees the string; then the box is freed.
    assertEquals(Alloc.live, base)
