package examples

import language.experimental.captureChecking

import ownership.*

final class Noisy(name: String) extends Drop:
  def drop(): Unit = println(s"  drop($name)")

private def section(title: String): Unit = println(s"\n== $title")

/** Runs `body` and reports the panic it is expected to raise. */
private def expectPanic(what: String)(body: => Any): Unit =
  try
    body
    println(s"  !! expected a panic for: $what")
  catch
    case e: BorrowError => println(s"  panic [borrow]    $what -> ${e.getMessage}")
    case e: OwnershipError => println(s"  panic [ownership] $what -> ${e.getMessage}")
    case e: IndexOutOfBoundsException => println(s"  panic [bounds]    $what -> ${e.getMessage}")

// ---------------------------------------------------------------------------
// Functions that receive a Box, the four ways Rust passes one
// ---------------------------------------------------------------------------

/** `fn show(x: &i32)`: shared borrow, the caller keeps ownership. */
inline def show(x: Ref[Int]^): Unit =
  println(s"  show sees ${x.get}")

/** `fn add_ten(x: &mut i32)`: mutable borrow, the caller keeps ownership. */
inline def addTen(x: RefMut[Int]^): Unit =
  x.update(_ + 10)

/** `fn consume(b: Box<i32>)`: takes ownership; the value is freed when this
 *  function returns, because it moves into the function's own region. */
def consume(b: Box[Int]^): Unit =
  Region: local =>
    val mine = b.moveTo(local)
    println(s"  consume owns ${mine.get}, live allocations = ${Alloc.live}")
  println(s"  consume returned, its box is freed: live allocations = ${Alloc.live}")

/** `fn doubled(b: Box<i32>) -> Box<i32>`: takes ownership and hands it back
 *  into the caller's region `r`. */
def doubled(b: Box[Int]^, r: Region^): Box[Int]^{r} =
  val mine = b.moveTo(r)
  mine.set(mine.get * 2)
  mine

@main def demo(): Unit =
  section("1. RAII: values are freed when their scope ends, newest first")
  Region: r =>
    r.defer(Noisy("first"))
    val b = r.box(42)
    r.defer(Noisy("second"))
    println(s"  *b = ${b.get}, live allocations = ${Alloc.live}")
  println(s"  after scope: live allocations = ${Alloc.live}")

  section("2. Move semantics")
  Region: r =>
    val a = r.box(7)
    val b = a.move()
    println(s"  b = ${b.get}")
    expectPanic("use after move")(a.get)
    b.drop()
    expectPanic("use after drop")(b.get)
    println(s"  live allocations after explicit drop = ${Alloc.live}")

  section("3. Borrowing: many & or one &mut")
  Region: r =>
    val n = r.box(10)
    n.borrow: x =>
      n.borrow: y =>
        println(s"  two shared borrows at once: ${x.get} and ${y.get}")
    n.borrowMut(m => m.update(_ * 2))
    println(s"  after &mut: ${n.get}")
    expectPanic("&mut while & is live")(n.borrow(_ => n.borrowMut(_.set(0))))
    expectPanic("two &mut at once")(n.borrowMut(_ => n.borrowMut(_.set(0))))
    // (the moved Box is dropped right away: a capturing value can't be typed as plain Any)
    expectPanic("move while borrowed")(n.borrow(_ => n.move().drop()))
    println(s"  value is still intact: ${n.get}")

  section("4. Returning ownership to an outer scope")
  Region: outer =>
    val survivor = Region: inner =>
      inner.defer(Noisy("inner scope"))
      val temp = inner.box(1L)
      val keep = inner.box(99L)
      keep.moveTo(outer) // `temp` dies with `inner`, `keep` lives on
    println(s"  survivor = ${survivor.get}, live allocations = ${Alloc.live}")

  section("5. Vec<A> and slices")
  Region: r =>
    val v = r.vec[Int]()
    for i <- 1 to 10 do v.push(i * i)
    println(s"  len = ${v.length}, capacity = ${v.capacity} (grew by realloc)")
    val sum = v.borrow[Int](s => s.foldLeft(0)(_ + _))
    println(s"  sum of squares = $sum")
    v.borrowMut: s =>
      for i <- 0 until s.length do s(i) = -s(i)
    println(s"  v(2) after negating = ${v(2)}")
    expectPanic("push while iterating")(v.borrow(s => s.foreach(_ => v.push(0))))
    expectPanic("index out of range")(v(99))

  section("6. Rc<A>: shared ownership")
  Region: r =>
    val a = r.rc(3.14)
    val b = a.cloneRc()
    val c = b.cloneRc()
    println(s"  strong count = ${a.strongCount}, value = ${c.get}")
    c.drop()
    println(s"  after dropping one handle: strong count = ${a.strongCount}")

  section("7. A panic still frees everything (unwinding)")
  expectPanic("explicit panic inside a scope"):
    Region: r =>
      r.defer(Noisy("guard during unwind"))
      r.box(123)
      throw OwnershipError("boom")

  section("8. Passing a Box to functions")
  Region: r =>
    val n = r.box(5)
    n.borrow(x => show(x))           // show(&n)
    n.borrowMut(x => addTen(x))      // add_ten(&mut n)
    println(s"  after add_ten: ${n.get}")
    val m = doubled(n, r)            // let m = doubled(n);
    println(s"  doubled gave back ${m.get}")
    expectPanic("use of n after passing it by value")(n.get)
    consume(m)                       // consume(m);
    expectPanic("use of m after consume(m)")(m.get)

  section("Summary")
  println(s"  live allocations at exit = ${Alloc.live}")
  assert(Alloc.live == 0, "memory leak!")
  println("  no leaks")
