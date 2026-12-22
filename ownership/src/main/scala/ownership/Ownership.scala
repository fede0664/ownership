package ownership

import language.experimental.captureChecking

import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*
import scala.scalanative.libc.stdlib
import scala.scalanative.libc.string.memcpy
import java.nio.charset.StandardCharsets.UTF_8
import scala.util.control.NonFatal

/* ============================================================================
 * Rust-style memory management on Scala Native.
 *
 * Static guarantees (Scala 3 capture checking):
 *   - Every owned value (Box, Vec, Rc) has type  T^{region}. It cannot leave
 *     the `Region: r => ...` block that owns it, so it can never be used
 *     after the region frees it. This plays the role of Rust lifetimes.
 *   - Every borrow (Ref, RefMut, Slice, SliceMut) is handed to a closure as a
 *     tracked capability `X^`. The closure's result type cannot mention it, so
 *     a reference can never outlive its borrow.
 *
 * Runtime guarantees (what rustc's borrow checker does statically):
 *   - aliasing XOR mutation: many `&` or exactly one `&mut`
 *   - no use after move, no double free, no move/drop while borrowed
 *   Violations throw `BorrowError` / `OwnershipError`, the analogue of a panic.
 *
 * Deallocation is deterministic: when a region ends (normally or by an
 * exception) it frees everything it still owns, newest first, as Rust drops
 * locals in reverse declaration order. There is no GC involvement: the memory
 * comes from malloc and goes back to free.
 * ========================================================================== */

class OwnershipError(msg: String) extends RuntimeException(msg)
final class BorrowError(msg: String) extends OwnershipError(msg)

/** malloc/free with a live-allocation counter so leaks are observable. */
object Alloc:
  // Atomic: `Bytes` can be freed by whichever thread drops the last handle.
  private val _live = java.util.concurrent.atomic.AtomicInteger(0)
  def live: Int = _live.get

  inline def malloc[A: Tag](n: Int): Ptr[A] =
    val p = stdlib.malloc(sizeof[A] * n.toUSize)
    if p == null then throw OutOfMemoryError("malloc failed")
    _live.incrementAndGet()
    p.asInstanceOf[Ptr[A]]

  inline def realloc[A: Tag](p: Ptr[A], n: Int): Ptr[A] =
    val q = stdlib.realloc(p.asInstanceOf[Ptr[Byte]], sizeof[A] * n.toUSize)
    if q == null then throw OutOfMemoryError("realloc failed")
    q.asInstanceOf[Ptr[A]]

  inline def free[A](p: Ptr[A]): Unit =
    stdlib.free(p.asInstanceOf[Ptr[Byte]])
    _live.decrementAndGet()

/** User-defined destructor, like `impl Drop for T`. */
trait Drop:
  def drop(): Unit

// ---------------------------------------------------------------------------
// Internal bookkeeping
// ---------------------------------------------------------------------------

/** Something a region frees when it ends, if it is still the owner. */
private[ownership] abstract class Droppable:
  private[ownership] var ownerId: Long = -1
  private[ownership] def release(): Unit

/** Heap storage plus the borrow flags that rustc would track statically. */
private[ownership] abstract class Resource extends Droppable:
  private var shared = 0
  private var exclusive = false
  private var freed = false

  protected def free0(): Unit
  private[ownership] def isFreed: Boolean = freed

  private[ownership] final def release(): Unit =
    if !freed then
      ensureUnborrowed("drop")
      free0()
      freed = true

  private[ownership] def ensureUnborrowed(op: String): Unit =
    if exclusive then throw BorrowError(s"cannot $op: value is mutably borrowed")
    if shared > 0 then throw BorrowError(s"cannot $op: value is borrowed ($shared shared borrow(s) live)")

  /** A one-off read: allowed unless a `&mut` is live. */
  private[ownership] def ensureReadable(): Unit =
    if exclusive then throw BorrowError("cannot borrow as immutable because it is also borrowed as mutable")

  private[ownership] def beginShared(): Unit =
    if exclusive then throw BorrowError("cannot borrow as immutable because it is also borrowed as mutable")
    shared += 1

  private[ownership] def endShared(): Unit = shared -= 1

  private[ownership] def beginMut(): Unit =
    if exclusive then throw BorrowError("cannot borrow as mutable more than once at a time")
    if shared > 0 then throw BorrowError("cannot borrow as mutable because it is also borrowed as immutable")
    exclusive = true

  private[ownership] def endMut(): Unit = exclusive = false

private[ownership] final class BoxCell[A](val ptr: Ptr[A]) extends Resource:
  protected def free0(): Unit = Alloc.free(ptr)

private[ownership] final class VecBuf[A](var ptr: Ptr[A], var cap: Int) extends Resource:
  var len = 0
  protected def free0(): Unit = Alloc.free(ptr)

  /** Append one element, doubling the buffer when full. Caller holds exclusive access. */
  def append(value: A)(using Tag[A]): Unit =
    if len == cap then
      cap = cap * 2
      ptr = Alloc.realloc(ptr, cap)
    ptr(len) = value
    len += 1

private[ownership] final class DropGuard(d: Drop) extends Droppable:
  private var done = false
  private[ownership] def release(): Unit =
    if !done then
      done = true
      d.drop()

// ---------------------------------------------------------------------------
// Regions: the scope that owns values (a Rust stack frame / lifetime 'r)
// ---------------------------------------------------------------------------

final class Region private ():
  val id: Long = Region.nextId()
  private var owned: List[Droppable] = Nil

  private[ownership] def adopt(d: Droppable): Unit =
    d.ownerId = id
    owned = d :: owned

  /** `Box::new(value)` */
  def box[A: Tag](value: A): Box[A]^{this} =
    val cell = BoxCell[A](Alloc.malloc[A](1))
    !cell.ptr = value
    adopt(cell)
    new Box(cell, this)

  /** `Vec::with_capacity(n)` */
  def vec[A: Tag](initialCapacity: Int = 4): Vec[A]^{this} =
    val cap = initialCapacity max 1
    val buf = VecBuf[A](Alloc.malloc[A](cap), cap)
    adopt(buf)
    new Vec(buf, this)

  /** `String::from(s)`: UTF-8 bytes in a heap buffer (a Rust `String` is a `Vec<u8>`). */
  def string(s: String): Vec[Byte]^{this} =
    val bytes = s.getBytes(UTF_8)
    val v = vec[Byte](bytes.length)
    var i = 0
    while i < bytes.length do
      v.push(bytes(i))
      i += 1
    v

  /** `Rc::new(value)` */
  def rc[A: Tag](value: A): Rc[A]^{this} = rcWith(value, _ => ())

  /** `Rc::new(String::from(s))`: a NUL-terminated UTF-8 buffer, freed with the last handle. */
  def rcString(s: String): Rc[CString]^{this} =
    val bytes = s.getBytes(UTF_8)
    val p = Alloc.malloc[Byte](bytes.length + 1)
    var i = 0
    while i < bytes.length do
      p(i) = bytes(i)
      i += 1
    p(bytes.length) = 0.toByte
    rcWith[CString](p, slot => Alloc.free(!slot))

  private def rcWith[A: Tag](value: A, dropValue: Ptr[A] -> Unit): Rc[A]^{this} =
    val rcBox = RcBox[A](Alloc.malloc[A](1), dropValue)
    !rcBox.ptr = value
    val handle = RcHandle(rcBox)
    adopt(handle)
    new Rc(handle, this)

  /** Run `d.drop()` when this region ends (RAII guard). */
  def defer(d: Drop): Unit = adopt(DropGuard(d))

  private def close(): Unit =
    var first: Option[Throwable] = None
    // `owned` is newest-first, which is Rust's drop order.
    for d <- owned do
      if d.ownerId == id then
        try d.release()
        catch case NonFatal(e) => if first.isEmpty then first = Some(e)
    owned = Nil
    first.foreach(e => throw e)

object Region:
  private var counter = 0L

  private def nextId(): Long =
    counter += 1
    counter

  /** Open a scope. Because `R` is chosen outside the closure, it cannot
   *  mention `r`, so nothing allocated in `r` can escape it. */
  def apply[R](body: (r: Region^) => R): R =
    val r = new Region()
    try body(r)
    finally r.close()

// ---------------------------------------------------------------------------
// Borrows: &T, &mut T, &[T], &mut [T]
// ---------------------------------------------------------------------------

sealed abstract class Loan:
  private var valid = true
  /** The borrow this one was carved out of (a sub-slice): it ends when that one ends. */
  private[ownership] var parent: Loan | Null = null
  private[ownership] def expire(): Unit = valid = false
  private[ownership] def check(): Unit =
    if !valid then throw BorrowError("reference used after its borrow ended")
    parent match
      case p: Loan => p.check()
      case _ => ()

/** `&A` */
sealed class Ref[A] private[ownership] (ptr: Ptr[A])(using Tag[A]) extends Loan:
  inline def get: A =
    check()
    !ptr

/** `&mut A` (usable wherever `&A` is expected, like a reborrow) */
final class RefMut[A] private[ownership] (ptr: Ptr[A])(using Tag[A]) extends Ref[A](ptr):
  inline def set(value: A): Unit =
    check()
    !ptr = value

  inline def update(inline f: A => A): Unit = set(f(get))

/** `&[A]` */
sealed class Slice[A] private[ownership] (ptr: Ptr[A], val length: Int)(using Tag[A]) extends Loan:
  private[ownership] def bounds(i: Int): Unit =
    if i < 0 || i >= length then
      throw IndexOutOfBoundsException(s"index out of bounds: the len is $length but the index is $i")

  inline def apply(i: Int): A =
    check()
    bounds(i)
    ptr(i)

  inline def foreach(inline f: A => Unit): Unit =
    var i = 0
    while i < length do
      f(apply(i))
      i += 1

  inline def foldLeft[B](z: B)(inline f: (B, A) => B): B =
    var acc = z
    var i = 0
    while i < length do
      acc = f(acc, apply(i))
      i += 1
    acc

  private[ownership] def sub(from: Int, until: Int): Slice[A] =
    check()
    if from < 0 || until < from || until > length then
      throw IndexOutOfBoundsException(s"range $from..$until out of bounds for slice of length $length")
    val s = new Slice[A](ptr + from, until - from)
    s.parent = this
    s

  private[ownership] def fixed[N <: Int](n: Int): Option[ArrayRef[A, N]] =
    check()
    if length != n then None
    else
      val a = new ArrayRef[A, N](ptr, length)
      a.parent = this
      Some(a)

/* Sub-borrows. They are extensions so the result can name the parent borrow `s`
 * in its capture set: a sub-slice can't outlive `s` (static), and it stops
 * working when `s`'s borrow ends (runtime). */
extension [A](s: Slice[A]^)
  /** `&s[from..until]` */
  def slice(from: Int, until: Int): Slice[A]^{s} = s.sub(from, until)

  /** `s.split_at(mid)`: `(&s[..mid], &s[mid..])`. Panics if `mid > len`. */
  def splitAt(mid: Int): (Slice[A]^{s}, Slice[A]^{s}) =
    if mid < 0 || mid > s.length then
      throw IndexOutOfBoundsException(s"mid > len: $mid > ${s.length}")
    (s.sub(0, mid), s.sub(mid, s.length))

  /** `<&[A; N]>::try_from(s).ok()`: a fixed-length view, if the length is exactly `N`. */
  def tryInto[N <: Int](using n: ValueOf[N]): Option[ArrayRef[A, N]^{s}] = s.fixed[N](n.value)

/** `&[A; N]`: a slice whose length `N` is part of its type. */
final class ArrayRef[A, N <: Int] private[ownership] (ptr: Ptr[A], length: Int)(using Tag[A])
    extends Slice[A](ptr, length)

/** `&mut [A]` */
final class SliceMut[A] private[ownership] (ptr: Ptr[A], length: Int)(using Tag[A])
    extends Slice[A](ptr, length):
  inline def update(i: Int, value: A): Unit =
    check()
    bounds(i)
    ptr(i) = value

// ---------------------------------------------------------------------------
// Owned values
// ---------------------------------------------------------------------------

/** `Box<A>`: unique owner of one heap value. */
final class Box[A] private[ownership] (cell: BoxCell[A], val region: Region^)(using Tag[A]):
  private var moved = false

  private def live(op: String): BoxCell[A] =
    if moved then throw OwnershipError(s"$op: use of moved value")
    if cell.isFreed then throw OwnershipError(s"$op: use after drop")
    cell

  /** `f(&self)` */
  def borrow[R](f: (ref: Ref[A]^) => R): R =
    val c = live("borrow")
    c.beginShared()
    val ref = new Ref[A](c.ptr)
    try f(ref)
    finally
      ref.expire()
      c.endShared()

  /** `f(&mut self)` */
  def borrowMut[R](f: (ref: RefMut[A]^) => R): R =
    val c = live("borrow_mut")
    c.beginMut()
    val ref = new RefMut[A](c.ptr)
    try f(ref)
    finally
      ref.expire()
      c.endMut()

  /** `*b`: same rules as a borrow, without allocating a closure. */
  inline def get: A =
    val c = live("get")
    c.ensureReadable()
    !c.ptr

  /** `*b = value` */
  inline def set(value: A): Unit =
    val c = live("set")
    c.ensureUnborrowed("assign")
    !c.ptr = value

  /** `let b = a;` ownership moves, `a` becomes unusable. */
  def move(): Box[A]^{region} =
    val c = live("move")
    c.ensureUnborrowed("move out")
    moved = true
    new Box(c, region)

  /** Move into another region, e.g. return ownership to a caller's scope. */
  def moveTo(dest: Region^): Box[A]^{dest} =
    val c = live("move")
    c.ensureUnborrowed("move out")
    moved = true
    dest.adopt(c)
    new Box(c, dest)

  /** `std::mem::drop(self)` */
  def drop(): Unit =
    val c = live("drop")
    c.release()
    moved = true

/** `Vec<A>`: growable heap buffer, reallocated on growth. */
final class Vec[A] private[ownership] (buf: VecBuf[A], val region: Region^)(using Tag[A]):
  private var moved = false

  private def live(op: String): VecBuf[A] =
    if moved then throw OwnershipError(s"$op: use of moved value")
    if buf.isFreed then throw OwnershipError(s"$op: use after drop")
    buf

  inline def length: Int = live("len").len
  inline def capacity: Int = live("capacity").cap

  /** `push(&mut self, value)`: needs exclusive access, like rustc requires. */
  def push(value: A): Unit =
    val b = live("push")
    b.beginMut()
    try b.append(value)
    finally b.endMut()

  /** `v[i]`: same rules as a borrow, without allocating a closure. */
  inline def apply(i: Int): A =
    val b = live("index")
    b.ensureReadable()
    if i < 0 || i >= b.len then
      throw IndexOutOfBoundsException(s"index out of bounds: the len is ${b.len} but the index is $i")
    b.ptr(i)

  def borrow[R](f: (s: Slice[A]^) => R): R =
    val b = live("borrow")
    b.beginShared()
    val s = new Slice[A](b.ptr, b.len)
    try f(s)
    finally
      s.expire()
      b.endShared()

  def borrowMut[R](f: (s: SliceMut[A]^) => R): R =
    val b = live("borrow_mut")
    b.beginMut()
    val s = new SliceMut[A](b.ptr, b.len)
    try f(s)
    finally
      s.expire()
      b.endMut()

  /** `v.clone()`: deep copy into a fresh heap buffer owned by the same region. */
  def cloneVec(): Vec[A]^{region} =
    val b = live("clone")
    b.ensureReadable()
    val copy = VecBuf[A](Alloc.malloc[A](b.cap), b.cap)
    memcpy(copy.ptr.asInstanceOf[Ptr[Byte]], b.ptr.asInstanceOf[Ptr[Byte]], sizeof[A] * b.len.toUSize)
    copy.len = b.len
    region.adopt(copy)
    new Vec(copy, region)

  /** `f(&mut self)` with the whole vector, not a slice: the borrower may also grow it. */
  def borrowMutVec[R](f: (v: VecMut[A]^) => R): R =
    val b = live("borrow_mut")
    b.beginMut()
    val v = new VecMut[A](b)
    try f(v)
    finally
      v.expire()
      b.endMut()

  def move(): Vec[A]^{region} =
    val b = live("move")
    b.ensureUnborrowed("move out")
    moved = true
    new Vec(b, region)

  def moveTo(dest: Region^): Vec[A]^{dest} =
    val b = live("move")
    b.ensureUnborrowed("move out")
    moved = true
    dest.adopt(b)
    new Vec(b, dest)

  def drop(): Unit =
    val b = live("drop")
    b.release()
    moved = true

/** `&mut Vec<A>`: exclusive access that can read, write and grow the vector. */
final class VecMut[A] private[ownership] (buf: VecBuf[A])(using Tag[A]) extends Loan:
  def length: Int =
    check()
    buf.len

  def apply(i: Int): A =
    check()
    if i < 0 || i >= buf.len then
      throw IndexOutOfBoundsException(s"index out of bounds: the len is ${buf.len} but the index is $i")
    buf.ptr(i)

  def push(value: A): Unit =
    check()
    buf.append(value)

/** `String::push_str`: append the UTF-8 bytes of `s`. */
extension (v: VecMut[Byte]^)
  def pushStr(s: String): Unit =
    val bytes = s.getBytes(UTF_8)
    var i = 0
    while i < bytes.length do
      v.push(bytes(i))
      i += 1

/** Read a byte vector made by `r.string(...)` back as a Scala `String` (for printing). */
extension (v: Vec[Byte]^)
  def asString: String =
    val n = v.length
    val arr = new Array[Byte](n)
    var i = 0
    while i < n do
      arr(i) = v(i)
      i += 1
    new String(arr, UTF_8)

// ---------------------------------------------------------------------------
// Rc<A>: shared ownership with a reference count
// ---------------------------------------------------------------------------

/** `dropValue` frees what the value itself owns (e.g. a string's bytes) when the last handle goes. */
private[ownership] final class RcBox[A](val ptr: Ptr[A], val dropValue: Ptr[A] -> Unit):
  var strong = 0

private[ownership] final class RcHandle[A](val rcBox: RcBox[A]) extends Droppable:
  rcBox.strong += 1
  var released = false

  private[ownership] def release(): Unit =
    if !released then
      released = true
      rcBox.strong -= 1
      if rcBox.strong == 0 then
        rcBox.dropValue(rcBox.ptr)
        Alloc.free(rcBox.ptr)

final class Rc[A] private[ownership] (handle: RcHandle[A], val region: Region^)(using Tag[A]):
  private def live: RcHandle[A] =
    if handle.released then throw OwnershipError("use of dropped Rc")
    handle

  /** Shared, read-only access, as `Deref for Rc<A>`. */
  inline def get: A = !live.rcBox.ptr
  inline def strongCount: Int = live.rcBox.strong

  /** `Rc::clone(&rc)`: a new owning handle, same allocation. */
  def cloneRc(): Rc[A]^{region} =
    val h = RcHandle(live.rcBox)
    region.adopt(h)
    new Rc(h, region)

  def drop(): Unit = live.release()

/** Read the string held by `r.rcString(...)` (for printing). */
extension (rc: Rc[CString]^)
  def asString: String = fromCString(rc.get, UTF_8)
