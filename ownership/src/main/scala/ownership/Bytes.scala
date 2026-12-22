package ownership

import language.experimental.captureChecking

import scala.scalanative.unsafe.*
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.atomic.AtomicInteger

/* ============================================================================
 * `bytes::Bytes`: a `'static`, thread-safe view into a shared heap buffer.
 *
 * Unlike Box/Vec/Rc, a `Bytes` belongs to no region: it is not `^{r}`, so it
 * can be handed to another fiber or thread, as Rust's `'static + Send` allows.
 * What frees the memory is the atomic count of live handles (an `Arc`): the
 * handle whose `drop()` brings it to zero calls `free`, on whatever thread
 * that happens to be.
 *
 * Every handle must be dropped exactly once, or moved and its new owner
 * dropped. Rust inserts those drops for you; here they are explicit, so give
 * each handle one owner (one task) at a time and release it in a finalizer
 * (`guarantee`, `Resource`, `try/finally`).
 * ========================================================================== */

/** The shared allocation and its strong count. */
private[ownership] final class SharedBuf(val ptr: Ptr[Byte]):
  private val strong = AtomicInteger(1)
  def count: Int = strong.get
  def retain(): Unit = strong.incrementAndGet()
  def release(): Unit =
    if strong.decrementAndGet() == 0 then Alloc.free(ptr)

/** One owning handle: a window `[offset, offset + len)` into a shared buffer. */
final class Bytes private (buf: SharedBuf, private var offset: Int, private var len: Int):
  private var moved = false
  private var dropped = false

  private def live(op: String): Unit =
    if dropped then throw OwnershipError(s"$op: use after drop")
    if moved then throw OwnershipError(s"$op: use of moved value")

  def length: Int =
    live("len")
    len

  def isEmpty: Boolean = length == 0

  /** `b[i]` */
  def apply(i: Int): Byte =
    live("index")
    if i < 0 || i >= len then
      throw IndexOutOfBoundsException(s"index out of bounds: the len is $len but the index is $i")
    buf.ptr(offset + i)

  /** Handles (on any thread) that still share this allocation. */
  def refCount: Int =
    live("ref_count")
    buf.count

  /** `self.split_to(at)`: returns `[0, at)` as a new handle and advances this view to
   *  `[at, len)`. A refcount bump, no byte copied. Panics if `at > len`. */
  def splitTo(at: Int): Bytes =
    live("split_to")
    if at < 0 || at > len then throw IndexOutOfBoundsException(s"split_to out of bounds: $at <= $len")
    buf.retain()
    val head = new Bytes(buf, offset, at)
    offset += at
    len -= at
    head

  /** `self.clone()`: another handle on the same view. A refcount bump, no byte copied. */
  def cloneBytes(): Bytes =
    live("clone")
    buf.retain()
    new Bytes(buf, offset, len)

  /** `let b = a;` this handle becomes unusable; the count doesn't change. */
  def move(): Bytes =
    live("move")
    moved = true
    new Bytes(buf, offset, len)

  /** `drop(self)`: the last handle frees the buffer. */
  def drop(): Unit =
    live("drop")
    dropped = true
    buf.release()

  /** The view as a Scala `String` (for printing; copies). */
  def asString: String =
    live("as_string")
    val arr = new Array[Byte](len)
    var i = 0
    while i < len do
      arr(i) = buf.ptr(offset + i)
      i += 1
    new String(arr, UTF_8)

object Bytes:
  /** `Bytes::copy_from_slice(src)`: one malloc, refcount 1. */
  def copyFrom(src: Array[Byte]): Bytes =
    val p = Alloc.malloc[Byte](src.length max 1)
    var i = 0
    while i < src.length do
      p(i) = src(i)
      i += 1
    new Bytes(SharedBuf(p), 0, src.length)

  def from(s: String): Bytes = copyFrom(s.getBytes(UTF_8))
