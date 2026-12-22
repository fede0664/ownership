package ownership.test

import language.experimental.captureChecking

import scala.collection.mutable.ListBuffer

import ownership.*

object OwnershipTestSuite:
  // -------------------------------------------------------------------------
  // Functions that receive a Box, the four ways Rust passes one
  // -------------------------------------------------------------------------

  /** `fn show(x: &i32) -> i32`: shared borrow, the caller keeps ownership. */
  inline def show(x: Ref[Int]^): Int = x.get

  /** `fn add_ten(x: &mut i32)`: mutable borrow, the caller keeps ownership. */
  inline def addTen(x: RefMut[Int]^): Unit =
    x.update(_ + 10)

  /** `fn consume(b: Box<i32>) -> i32`: takes ownership; the value is freed when this
   *  function returns, because it moves into the function's own region. */
  def consume(b: Box[Int]^): Int =
    Region: local =>
      val mine = b.moveTo(local)
      mine.get

  /** `fn doubled(b: Box<i32>) -> Box<i32>`: takes ownership and hands it back
   *  into the caller's region `r`. */
  def doubled(b: Box[Int]^, r: Region^): Box[Int]^{r} =
    val mine = b.moveTo(r)
    mine.set(mine.get * 2)
    mine

class OwnershipTestSuite extends munit.FunSuite:
  import OwnershipTestSuite.*

  private var base = 0

  override def beforeEach(context: BeforeEach): Unit = base = Alloc.live

  override def afterEach(context: AfterEach): Unit =
    assertEquals(Alloc.live, base, "memory leak!")

  test("1. RAII: values are freed when their scope ends, newest first"):
    val log = ListBuffer.empty[String]
    Region: r =>
      r.defer(Noisy("first", log))
      val b = r.box(42)
      r.defer(Noisy("second", log))
      assertEquals(b.get, 42)
      assertEquals(Alloc.live - base, 1)
      assertEquals(log.toList, Nil)
    assertEquals(log.toList, List("second", "first"))
    assertEquals(Alloc.live, base)

  test("2. Move semantics"):
    Region: r =>
      val a = r.box(7)
      val b = a.move()
      assertEquals(b.get, 7)
      intercept[OwnershipError](a.get) // use after move
      b.drop()
      intercept[OwnershipError](b.get) // use after drop
      assertEquals(Alloc.live, base)

  test("3. Borrowing: many & or one &mut"):
    Region: r =>
      val n = r.box(10)
      val sum = n.borrow: x =>
        n.borrow: y =>
          x.get + y.get // two shared borrows at once
      assertEquals(sum, 20)
      n.borrowMut(m => m.update(_ * 2))
      assertEquals(n.get, 20)
      intercept[BorrowError](n.borrow(_ => n.borrowMut(_.set(0))))    // &mut while & is live
      intercept[BorrowError](n.borrowMut(_ => n.borrowMut(_.set(0)))) // two &mut at once
      // (the moved Box is dropped right away: a capturing value can't be typed as plain Any)
      intercept[BorrowError](n.borrow(_ => n.move().drop()))          // move while borrowed
      assertEquals(n.get, 20) // value is still intact

  test("4. Returning ownership to an outer scope"):
    val log = ListBuffer.empty[String]
    Region: outer =>
      val survivor = Region: inner =>
        inner.defer(Noisy("inner scope", log))
        val temp = inner.box(1L)
        val keep = inner.box(99L)
        keep.moveTo(outer) // `temp` dies with `inner`, `keep` lives on
      assertEquals(log.toList, List("inner scope"))
      assertEquals(survivor.get, 99L)
      assertEquals(Alloc.live - base, 1)

  test("5. Vec<A> and slices"):
    Region: r =>
      val v = r.vec[Int]()
      for i <- 1 to 10 do v.push(i * i)
      assertEquals(v.length, 10)
      assert(v.capacity >= 10, "grew by realloc")
      val sum = v.borrow[Int](s => s.foldLeft(0)(_ + _))
      assertEquals(sum, 385) // sum of squares 1..10
      v.borrowMut: s =>
        for i <- 0 until s.length do s(i) = -s(i)
      assertEquals(v(2), -9)
      intercept[BorrowError](v.borrow(s => s.foreach(_ => v.push(0)))) // push while iterating
      intercept[IndexOutOfBoundsException](v(99))

  test("6. Rc<A>: shared ownership"):
    Region: r =>
      val a = r.rc(3.14)
      val b = a.cloneRc()
      val c = b.cloneRc()
      assertEquals(a.strongCount, 3)
      assertEquals(c.get, 3.14)
      c.drop()
      assertEquals(a.strongCount, 2)

  test("7. A panic still frees everything (unwinding)"):
    val log = ListBuffer.empty[String]
    val e = intercept[OwnershipError]:
      Region: r =>
        r.defer(Noisy("guard during unwind", log))
        r.box(123)
        throw OwnershipError("boom")
    assertEquals(e.getMessage, "boom")
    assertEquals(log.toList, List("guard during unwind"))
    assertEquals(Alloc.live, base)

  test("8. Passing a Box to functions"):
    Region: r =>
      val n = r.box(5)
      assertEquals(n.borrow(x => show(x)), 5) // show(&n)
      n.borrowMut(x => addTen(x))             // add_ten(&mut n)
      assertEquals(n.get, 15)
      val m = doubled(n, r)                   // let m = doubled(n);
      assertEquals(m.get, 30)
      intercept[OwnershipError](n.get)        // use of n after passing it by value
      assertEquals(consume(m), 30)            // consume(m);
      assertEquals(Alloc.live, base)          // its box was freed when consume returned
      intercept[OwnershipError](m.get)        // use of m after consume(m)
