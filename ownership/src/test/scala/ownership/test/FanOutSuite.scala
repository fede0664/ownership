package ownership.test

import scala.concurrent.duration.*

import cats.effect.{Deferred, IO, Ref}
import cats.effect.std.Supervisor
import munit.CatsEffectSuite

import ownership.*

/* Rust (tokio + bytes):
 *   #[derive(Clone)] struct AsyncMessage { topic: Bytes, payload: Bytes }
 *   fn parse_async(mut frame: Bytes) -> Option<AsyncMessage>
 *   async fn fan_out_frame(raw_frame: Bytes)   // tokio::spawn × 2
 *
 * Rust drops each handle at the end of its owner's scope. Here a value is
 * dropped explicitly, at exactly the places rustc would insert the drop.
 */
object FanOutSuite:
  /** `#[derive(Clone)] struct AsyncMessage`: two sub-slices of the original frame. */
  final class AsyncMessage(val topic: Bytes, val payload: Bytes):
    /** `msg.clone()`: two atomic refcount bumps, no byte copied. */
    def cloneMsg(): AsyncMessage = AsyncMessage(topic.cloneBytes(), payload.cloneBytes())
    def move(): AsyncMessage = AsyncMessage(topic.move(), payload.move())
    def drop(): Unit =
      topic.drop()
      payload.drop()

  /** `fn parse_async(mut frame: Bytes) -> Option<AsyncMessage>`: owns `frame`. */
  def parseAsync(frame: Bytes): Option[AsyncMessage] =
    if frame.isEmpty then
      frame.drop()
      return None
    val lenByte = frame.splitTo(1)
    val topicLen = lenByte(0) & 0xff
    lenByte.drop() // the temporary from `split_to(1)[0]`
    if frame.length < topicLen then
      frame.drop()
      return None
    val topic = frame.splitTo(topicLen)
    val payload = frame.move()
    Some(AsyncMessage(topic, payload))

  /** `tokio::spawn(async move { ... })`: the task owns `msg` and drops it when it
   *  finishes, also if it fails or is cancelled. */
  def spawn(msg: AsyncMessage)(work: AsyncMessage => IO[Unit])(using sup: Supervisor[IO]): IO[Unit] =
    sup.supervise(IO.defer(work(msg)).guarantee(IO(msg.drop()))).void

  type Worker = AsyncMessage => IO[Unit]

  /** `async fn fan_out_frame(raw_frame: Bytes)`, with the two task bodies passed in. */
  def fanOutFrame(rawFrame: Bytes)(workerA: Worker, workerB: Worker)(using Supervisor[IO]): IO[Unit] =
    IO(parseAsync(rawFrame.move())).flatMap:
      case None => IO.unit
      case Some(msg) =>
        val m1 = msg.cloneMsg()
        val m2 = msg.move()
        spawn(m1)(workerA) >> spawn(m2)(workerB)

  def frame(topic: String, payload: String): Bytes =
    Bytes.copyFrom(Array(topic.length.toByte) ++ topic.getBytes ++ payload.getBytes)

class FanOutSuite extends CatsEffectSuite:
  import FanOutSuite.*

  test("parse_async splits topic and payload out of one allocation"):
    val base = Alloc.live
    val msg = parseAsync(frame("alerts", "disk 93% full")).get
    assertEquals(msg.topic.asString, "alerts")
    assertEquals(msg.payload.asString, "disk 93% full")
    assertEquals(Alloc.live, base + 1) // no copy: still the one buffer
    assertEquals(msg.payload.refCount, 2) // topic + payload
    msg.drop()
    assertEquals(Alloc.live, base)

  test("parse_async returns None and frees the frame"):
    val base = Alloc.live
    assertEquals(parseAsync(Bytes.copyFrom(Array.emptyByteArray)).map(_ => ()), None)
    assertEquals(parseAsync(Bytes.from("\u0009short")).map(_ => ()), None) // topic_len 9 > 5
    assertEquals(Alloc.live, base)

  test("both workers see the same buffer; the last one to finish frees it"):
    val base = Alloc.live
    for
      go <- Deferred[IO, Unit]
      seen <- Ref[IO].of(List.empty[String])
      worker = (name: String) =>
        (m: AsyncMessage) => go.get >> seen.update(s"$name ${m.topic.asString} ${m.payload.length}" :: _)
      _ <- Supervisor[IO](await = true).use: sup =>
        given Supervisor[IO] = sup
        for
          _ <- fanOutFrame(frame("alerts", "disk 93% full"))(worker("A"), worker("B"))
          // fan_out_frame has returned; both workers hold their views, nothing copied
          _ <- IO(assertEquals(Alloc.live, base + 1))
          _ <- go.complete(())
        yield ()
      _ <- seen.get.map(s => assertEquals(s.sorted, List("A alerts 13", "B alerts 13")))
    yield assertEquals(Alloc.live, base)

  test("the buffer stays alive until the slower worker drops its handles"):
    val base = Alloc.live
    for
      liveWhenAlone <- Deferred[IO, Int]
      _ <- Supervisor[IO](await = true).use: sup =>
        given Supervisor[IO] = sup
        fanOutFrame(frame("t", "payload"))(
          _ => IO.unit, // A finishes at once and drops its two handles
          m =>
            // B waits until it holds the only handles (its topic + payload) ...
            (IO.cede >> IO(m.payload.refCount)).iterateUntil(_ == 2).timeout(5.seconds) >>
              // ... and the buffer is still allocated, because B has not dropped yet
              IO(Alloc.live).flatMap(liveWhenAlone.complete).void
        )
      seen <- liveWhenAlone.tryGet
    yield
      assertEquals(seen, Some(base + 1))
      assertEquals(Alloc.live, base) // B's drop freed it

  test("a failing worker still drops its handles"):
    val base = Alloc.live
    Supervisor[IO](await = true)
      .use: sup =>
        given Supervisor[IO] = sup
        fanOutFrame(frame("t", "boom"))(_ => IO.raiseError(RuntimeException("worker A failed")), _ => IO.unit)
      .map(_ => assertEquals(Alloc.live, base))

  test("cancelled workers still drop their handles"):
    val base = Alloc.live
    Supervisor[IO](await = false) // on close: cancel the tasks instead of waiting
      .use: sup =>
        given Supervisor[IO] = sup
        fanOutFrame(frame("t", "stuck"))(_ => IO.never, _ => IO.never)
      .map(_ => assertEquals(Alloc.live, base))

  test("the frame is moved into fan_out_frame"):
    val raw = frame("t", "x")
    Supervisor[IO](await = true).use: sup =>
      given Supervisor[IO] = sup
      fanOutFrame(raw)(_ => IO.unit, _ => IO.unit) >>
        IO(intercept[OwnershipError](raw.length)).void
