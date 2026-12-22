package ownership.test

import language.experimental.captureChecking

import ownership.*

/* Rust:
 *   struct Packet<'a> { header: &'a [u8; 4], payload: &'a [u8] }
 *   fn parse_frame<'a>(frame: &'a [u8]) -> Option<Packet<'a>>
 *   fn process_connection(socket_buf: Vec<u8>) -> usize
 */
object ParseFrameSuite:
  final class Packet(val header: ArrayRef[Byte, 4]^, val payload: Slice[Byte]^)

  def parseFrame(frame: Slice[Byte]^): Option[Packet^{frame}] =
    if frame.length < 4 then return None
    val (headerSlice, payload) = frame.splitAt(4)
    headerSlice.tryInto[4].map(header => Packet(header, payload))

  def processConnection(socketBuf: Vec[Byte]^): Int =
    Region: local =>
      val buf = socketBuf.moveTo(local)
      var total = 0
      buf.borrow: frame =>
        parseFrame(frame) match
          case Some(pkt) => total += pkt.payload.length
          case None => ()
      total

  def bytes(r: Region^, xs: Int*): Vec[Byte]^{r} =
    val v = r.vec[Byte](xs.length)
    xs.foreach(x => v.push(x.toByte))
    v

class ParseFrameSuite extends munit.FunSuite:
  import ParseFrameSuite.*

  test("process_connection counts payload bytes and frees the buffer"):
    val base = Alloc.live
    Region: r =>
      val buf = bytes(r, 1, 2, 3, 4, 10, 20, 30)
      assertEquals(processConnection(buf), 3)
      assertEquals(Alloc.live, base) // freed inside processConnection, not at `r`'s end
      intercept[OwnershipError](buf.length) // moved
    assertEquals(Alloc.live, base)

  test("short frame parses to None"):
    Region: r =>
      assertEquals(processConnection(bytes(r, 1, 2, 3)), 0)
      assertEquals(processConnection(bytes(r, 1, 2, 3, 4)), 0) // header only, empty payload

  test("header and payload view the frame's bytes"):
    Region: r =>
      val buf = bytes(r, 9, 8, 7, 6, 5, 4)
      buf.borrow: frame =>
        val pkt = parseFrame(frame).get
        assertEquals((0 until 4).map(pkt.header(_)).toList, List[Byte](9, 8, 7, 6))
        assertEquals((0 until pkt.payload.length).map(pkt.payload(_)).toList, List[Byte](5, 4))

  test("tryInto rejects the wrong length; split_at panics past the end"):
    Region: r =>
      bytes(r, 1, 2, 3).borrow: s =>
        assert(s.tryInto[4].isEmpty)
        assert(s.tryInto[3].isDefined)
        intercept[IndexOutOfBoundsException](s.splitAt(4))

  test("a sub-slice shares its parent borrow and leaves nothing behind"):
    Region: r =>
      val buf = bytes(r, 1, 2, 3)
      buf.borrow: s =>
        val tail = s.slice(1, 3)
        assertEquals(tail(0), 2.toByte)
      buf.borrowMut(m => m(0) = 42) // no shared borrow is left behind by the sub-slice
      assertEquals(buf(0), 42.toByte)
