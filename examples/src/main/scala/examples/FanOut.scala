package examples

import scala.concurrent.duration.*

import cats.effect.{IO, IOApp}
import cats.effect.std.Supervisor
import ownership.*

/* Rust (tokio + bytes):
 *   #[derive(Clone)] struct AsyncMessage { topic: Bytes, payload: Bytes }
 *   fn parse_async(mut frame: Bytes) -> Option<AsyncMessage>
 *   async fn fan_out_frame(raw_frame: Bytes)   // tokio::spawn × 2
 *
 * Rust drops each handle at the end of its owner's scope. Here a value is
 * dropped explicitly, at exactly the places rustc would insert the drop.
 */

/** `#[derive(Clone)] struct AsyncMessage`: two sub-slices of the original frame. */
final class AsyncMessage(val topic: Bytes, val payload: Bytes):
  /** `msg.clone()`: two atomic refcount bumps, no byte copied. */
  def cloneMsg(): AsyncMessage = AsyncMessage(topic.cloneBytes(), payload.cloneBytes())

  /** `let m2 = msg;` */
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
  val topicLen = lenByte(0) & 0xff // `as usize`: unsigned
  lenByte.drop() // the temporary from `split_to(1)[0]` dies at the end of its statement
  if frame.length < topicLen then
    frame.drop()
    return None
  // `split_to` advances the view and bumps the refcount: zero payload copy
  val topic = frame.splitTo(topicLen)
  val payload = frame.move()
  Some(AsyncMessage(topic, payload))

/** `tokio::spawn(async move { ... })`: the task owns `msg` and drops it when it
 *  finishes, also if it fails or is cancelled. */
def spawn(msg: AsyncMessage)(work: AsyncMessage => IO[Unit])(using sup: Supervisor[IO]): IO[Unit] =
  sup.supervise(IO.defer(work(msg)).guarantee(IO(msg.drop()))).void

/** `async fn fan_out_frame(raw_frame: Bytes)`: owns `rawFrame`. */
def fanOutFrame(rawFrame: Bytes)(using Supervisor[IO]): IO[Unit] =
  IO(parseAsync(rawFrame.move())).flatMap:
    case None => IO.unit
    case Some(msg) =>
      val m1 = msg.cloneMsg() // cheap atomic refcount bump
      val m2 = msg.move()

      // Both tasks own `'static` views into the exact same underlying buffer.
      for
        _ <- spawn(m1): m =>
          IO.println(s"Worker A processing ${m.payload.length} bytes (topic ${m.topic.asString})")
        _ <- spawn(m2): m =>
          IO.sleep(50.millis).flatMap: _ => // finishes last, so it frees the buffer
            IO.println(s"Worker B archiving ${m.payload.length} bytes, handles left: ${m.payload.refCount}")
      yield ()
// The underlying allocation is freed when the last worker finishes.

object FanOut extends IOApp.Simple:
  private def frame(topic: String, payload: String): Bytes =
    Bytes.copyFrom(Array(topic.length.toByte) ++ topic.getBytes ++ payload.getBytes)

  def run: IO[Unit] =
    // `await = true`: on close, wait for the spawned tasks (like awaiting their JoinHandles).
    Supervisor[IO](await = true).use: sup =>
      given Supervisor[IO] = sup
      for
        raw <- IO(frame("alerts", "disk 93% full"))
        _ <- IO.println(s"Live allocations before: ${Alloc.live}")
        _ <- fanOutFrame(raw) // ownership moves into the call
        _ <- IO.println(s"fan_out_frame returned, workers still running: live = ${Alloc.live}")
        _ <- fanOutFrame(Bytes.from("\u0009short")) // topic_len 9 > 5 bytes left: None
      yield ()
    *> IO.println(s"All workers done: live allocations = ${Alloc.live}")
