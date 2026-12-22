package examples
import language.experimental.captureChecking
import ownership.*

/* Rust:
 *   let mut message = String::from("Rust");
 *   let len = calculate_length(&message);   // shared borrow
 *   append_world(&mut message);             // exclusive borrow
 */

/** `fn calculate_length(s: &String) -> usize`: borrows, does not own. */
def calculateLength(s: Slice[Byte]^): Int =
  s.length
// `s` goes out of scope here, but it doesn't own the bytes, so nothing is freed.

/** `fn append_world(s: &mut String)` */
def appendWorld(s: VecMut[Byte]^): Unit =
  s.pushStr(" memory safety")

@main def borrowString(): Unit =
  Region: r =>
    val message = r.string("Rust")

    // Shared borrow: any number of readers at once.
    val len = message.borrow(s => calculateLength(s)) // calculate_length(&message)
    println(s"'${message.asString}' has length $len.")

    // Exclusive borrow: only ONE at a time, and no readers while it is live.
    message.borrowMutVec(s => appendWorld(s)) // append_world(&mut message)
    println(s"Updated: ${message.asString}")

    // What rustc rejects at compile time (E0502) is a run-time panic here:
    try message.borrow(_ => message.borrowMutVec(s => appendWorld(s)))
    catch case e: BorrowError => println(s"&mut while & is live -> ${e.getMessage}")
