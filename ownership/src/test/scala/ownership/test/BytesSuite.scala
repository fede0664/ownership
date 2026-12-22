package ownership.test

import language.experimental.captureChecking

import ownership.*

class BytesSuite extends munit.FunSuite:

  test("split_to shares the buffer; the last drop frees it"):
    val base = Alloc.live
    val frame = Bytes.from("\u0003abcpayload")
    assertEquals(Alloc.live, base + 1)
    val len = frame.splitTo(1)
    assertEquals(len(0), 3.toByte)
    val topic = frame.splitTo(3)
    assertEquals(topic.asString, "abc")
    assertEquals(frame.asString, "payload")
    assertEquals(frame.refCount, 3)
    len.drop()
    topic.drop()
    assertEquals(Alloc.live, base + 1) // `frame` still holds it
    frame.drop()
    assertEquals(Alloc.live, base)

  test("clone bumps the count, move doesn't"):
    val base = Alloc.live
    val a = Bytes.from("xyz")
    val b = a.cloneBytes()
    val c = a.move()
    assertEquals(c.refCount, 2)
    intercept[OwnershipError](a.length)
    b.drop()
    c.drop()
    assertEquals(Alloc.live, base)

  test("use after drop and double drop panic"):
    val a = Bytes.from("x")
    a.drop()
    intercept[OwnershipError](a(0))
    intercept[OwnershipError](a.drop())

  test("split_to past the end panics and changes nothing"):
    val a = Bytes.from("ab")
    intercept[IndexOutOfBoundsException](a.splitTo(3))
    assertEquals(a.refCount, 1)
    assertEquals(a.asString, "ab")
    a.drop()

  test("handles dropped on other threads free exactly once"):
    val base = Alloc.live
    val root = Bytes.from("shared")
    val threads = (1 to 8).map: _ =>
      val mine = root.cloneBytes() // cloned here, moved into the thread
      Thread(() => mine.drop())
    root.drop()
    threads.foreach(_.start())
    threads.foreach(_.join())
    assertEquals(Alloc.live, base)
