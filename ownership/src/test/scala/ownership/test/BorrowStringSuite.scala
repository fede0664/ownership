package ownership.test

import language.experimental.captureChecking

import ownership.*

/* Rust:
 *   let mut message = String::from("Rust");
 *   let len = calculate_length(&message);   // shared borrow
 *   append_world(&mut message);             // exclusive borrow
 */
object BorrowStringSuite:
  /** `fn calculate_length(s: &String) -> usize`: borrows, does not own. */
  def calculateLength(s: Slice[Byte]^): Int =
    s.length
  // `s` goes out of scope here, but it doesn't own the bytes, so nothing is freed.

  /** `fn append_world(s: &mut String)` */
  def appendWorld(s: VecMut[Byte]^): Unit =
    s.pushStr(" memory safety")

class BorrowStringSuite extends munit.FunSuite:
  import BorrowStringSuite.*

  test("shared borrow reads, exclusive borrow mutates"):
    val base = Alloc.live
    Region: r =>
      val message = r.string("Rust")

      // Shared borrow: any number of readers at once.
      val len = message.borrow(s => calculateLength(s)) // calculate_length(&message)
      assertEquals(len, 4)
      assertEquals(message.asString, "Rust")

      // Exclusive borrow: only ONE at a time, and no readers while it is live.
      message.borrowMutVec(s => appendWorld(s)) // append_world(&mut message)
      assertEquals(message.asString, "Rust memory safety")
    assertEquals(Alloc.live, base)

  test("&mut while & is live panics (rustc: E0502)"):
    Region: r =>
      val message = r.string("Rust")
      intercept[BorrowError](message.borrow(_ => message.borrowMutVec(s => appendWorld(s))))
      // the failed borrow left the value untouched
      assertEquals(message.asString, "Rust")
