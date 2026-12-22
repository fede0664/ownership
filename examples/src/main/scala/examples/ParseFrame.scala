package examples

import language.experimental.captureChecking
import ownership.*

/* Rust:
 *   struct Packet<'a> { header: &'a [u8; 4], payload: &'a [u8] }
 *   fn parse_frame<'a>(frame: &'a [u8]) -> Option<Packet<'a>>
 *   fn process_connection(socket_buf: Vec<u8>) -> usize
 */

/** `struct Packet<'a>`: two borrows into one frame. The lifetime `'a` is the
 *  capture set: a `Packet^{frame}` can't outlive the borrow `frame`. */
final class Packet(val header: ArrayRef[Byte, 4]^, val payload: Slice[Byte]^)

/** `fn parse_frame<'a>(frame: &'a [u8]) -> Option<Packet<'a>>` */
def parseFrame(frame: Slice[Byte]^): Option[Packet^{frame}] =
  if frame.length < 4 then return None
  val (headerSlice, payload) = frame.splitAt(4)
  // `header_slice.try_into().ok()?`
  headerSlice.tryInto[4].map(header => Packet(header, payload))

/** `fn process_connection(socket_buf: Vec<u8>) -> usize`: takes ownership of the buffer. */
def processConnection(socketBuf: Vec[Byte]^): Int =
  Region: local => // this function's stack frame
    val buf = socketBuf.moveTo(local)
    var totalPayloadBytes = 0

    buf.borrow: frame => // `&socket_buf`
      parseFrame(frame) match
        case Some(pkt) => totalPayloadBytes += pkt.payload.length
        case None => ()
    // `pkt` and `frame` are gone here; their borrows ended before `buf` is freed.

    totalPayloadBytes
  // `local` ends: the buffer is freed right here (free, no GC, no refcount).

@main def parseFrameDemo(): Unit =
  val bytes = Array[Byte](0x01, 0x02, 0x03, 0x04, 'h', 'e', 'l', 'l', 'o')
  Region: r =>
    val socketBuf = r.vec[Byte](bytes.length)
    bytes.foreach(socketBuf.push)
    println(s"Live heap allocations before: ${Alloc.live}")

    val total = processConnection(socketBuf) // ownership moves into the call
    println(s"Payload bytes: $total")
    println(s"Live heap allocations after:  ${Alloc.live}") // freed inside processConnection

    // `socket_buf` was moved: using it now panics (rustc: E0382 at compile time).
    try socketBuf.length
    catch case e: OwnershipError => println(s"Use of socketBuf after move -> ${e.getMessage}")

    // A frame shorter than the header parses to None.
    val short = r.vec[Byte]()
    short.push(0x01)
    println(s"Short frame payload bytes: ${processConnection(short)}")

  // A Packet can't escape the borrow it points into (compile error, like E0597):
  //   val leaked = buf.borrow(frame => parseFrame(frame))
