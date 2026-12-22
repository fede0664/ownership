# Ownership: Rust-style memory management in Scala Native + Scala 3 capture checking

Heap memory comes from `malloc` and is freed deterministically with `free`, never by the garbage
collector. Rust's ownership rules are enforced partly at compile time, through Scala 3 capture
checking, and partly at run time.

| Rust                                 | Here                                        | Enforced                 |
|--------------------------------------|---------------------------------------------|--------------------------|
| stack frame / lifetime `'r`          | `Region { r => ... }`                       | —                        |
| `Box<T>`, `Vec<T>`, `Rc<T>`          | `r.box(v)`, `r.vec[T]()`, `r.rc(v)` → `T^{r}` | static: can't escape `r` |
| drop at end of scope, reverse order  | region frees everything it owns, newest first | runtime, deterministic   |
| `impl Drop`                          | `r.defer(x: Drop)`                          | runtime                  |
| `let b = a;` (move)                  | `a.move()`, `a.moveTo(outerRegion)`         | use-after-move panics    |
| `drop(x)`                            | `x.drop()`                                  | double free impossible   |
| `&T`, `&mut T`, `&[T]`, `&mut [T]`   | `borrow { (r: Ref[T]^) => ... }`, `borrowMut`, slices | static: ref can't outlive borrow |
| `&s[a..b]`, `s.split_at(n)`          | `s.slice(a, b)`, `s.splitAt(n)` → `Slice[T]^{s}` | static: can't outlive `s`; runtime: dies with `s`'s borrow |
| `&[T; N]`, `try_into()`              | `ArrayRef[T, N]`, `s.tryInto[N]` → `Option[ArrayRef[T, N]^{s}]` | length checked at run time |
| struct with lifetime `Packet<'a>`    | class holding borrows, typed `Packet^{frame}` | static: can't outlive `frame` |
| aliasing XOR mutability              | borrow flags (like `RefCell`)               | runtime `BorrowError`    |
| `Rc::clone`, strong count            | `rc.cloneRc()`, `rc.strongCount`            | runtime                  |
| `bytes::Bytes` (`'static`, `Send`)   | `Bytes`: atomic refcount, views share one buffer | runtime (see below)  |
| panic unwinding frees resources      | `try/finally` in `Region.apply`             | runtime                  |

## How the static part works

```scala
def apply[R](body: (r: Region^) => R): R
def borrow[R](f: (ref: Ref[A]^) => R): R
```

`r` and `ref` are *tracked capabilities* (`^`). The result type `R` is fixed outside the closure,
so it can't mention them. A `Box[Int]^{r}`, or a closure that captures `ref`, therefore can't
leave its scope. The files in `neg/` are meant to be rejected by the compiler for exactly this
reason. They are the equivalents of Rust's `E0597` ("does not live long enough") and of
dangling-pointer errors.

Sub-borrows use the same mechanism. `splitAt`, `slice` and `tryInto` return values typed
`^{s}`, where `s` is the slice they came from. A struct that holds them carries that capture set, as
a Rust struct carries its lifetime parameter. So `parseFrame(frame: Slice[Byte]^): Option[Packet^{frame}]`
is the Scala form of `fn parse_frame<'a>(frame: &'a [u8]) -> Option<Packet<'a>>`, and returning
the `Packet` out of `borrow` is a compile error. These methods are extensions on `s: Slice[A]^`
because, inside a class, `this` can't be named in a capture set.

The "many `&` or one `&mut`" rule is checked at run time (like `RefCell`), because plain capture
checking doesn't track exclusivity. Scala 3's experimental separation checking is aimed at that
rule. It could later replace the borrow flags with compile-time errors.

## `Bytes`: shared buffers across tasks

`Bytes` mirrors `bytes::Bytes`. It belongs to no region, so it is not `^{r}` and can be handed to
another fiber or thread. Each handle is a view into one shared `malloc` buffer. The buffer keeps an
atomic count of handles, and the handle that brings the count to zero frees the buffer, on whichever
thread that happens. `splitTo` and `cloneBytes` only add one to the count; no bytes are copied.

Because `Bytes` is untracked, the compiler checks nothing about it. Rust drops each handle at the end
of its owner's scope; here every handle must be dropped explicitly, exactly once, or moved and then
dropped by its new owner. A double drop or a use after drop panics; a missing drop leaks. In
cats-effect, put the drop in a finalizer (`guarantee`, `Resource`) so it also runs when a task
fails or is cancelled:

```scala
// tokio::spawn(async move { ... }): the task owns msg and drops it when done
sup.supervise(IO.defer(work(msg)).guarantee(IO(msg.drop())))
```

`Alloc.live`, the count of live allocations, is atomic for the same reason.

## Garbage collector

The handles, borrow objects and closures are ordinary small Scala objects. Only the values'
storage (box contents, vector buffers, Rc payloads, `Bytes` buffers) is in `malloc` memory.

- The sbt build uses Scala Native's default GC, which reclaims those small objects. The
  cats-effect example needs it.
- `project.scala` (scala-cli) builds with no GC (`//> using nativeGc none`). Small objects then come
  from a bump allocator and are kept until the process exits. Keep handle creation out of
  long-running hot loops, or reuse handles there.

Either way, the GC never frees the `malloc` memory: regions and refcounts do.

## Layout

- `ownership/src/main/scala/ownership/`: the library (`Ownership.scala`, `Bytes.scala`).
- `ownership/src/test/scala/ownership/test/`: munit suites, one per example, plus the library's
  own tests. Every test checks that the live allocation count returns to its starting value.
- `examples/src/main/scala/examples/`: the same examples as runnable programs.
- `ownership/src/main/scala/ownership/neg/`: code the compiler must reject. The files are commented
  out. Uncomment one and compile to see it rejected.

| Example         | Rust idea                                             | Program               | Suite                 |
|-----------------|-------------------------------------------------------|-----------------------|-----------------------|
| `Demo`          | RAII, moves, borrows, `Vec`, `Rc`, unwinding          | `examples.demo`       | `OwnershipTestSuite`  |
| `MoveClone`     | copy vs move vs `clone`                               | `examples.moveClone`  | `MoveCloneSuite`      |
| `BorrowString`  | `&String` and `&mut String`                           | `examples.borrowString` | `BorrowStringSuite` |
| `SmartPointers` | `Box` and `Rc`                                        | `examples.smartPointers` | `SmartPointersSuite` |
| `ParseFrame`    | struct of borrows with a lifetime, `split_at`, `try_into` | `examples.parseFrameDemo` | `ParseFrameSuite` |
| `FanOut`        | `Bytes` shared by two spawned tasks (cats-effect instead of tokio) | `examples.FanOut` | `FanOutSuite` |

## Run

Requires clang (Scala Native).

```sh
sbt ownershipNative/test
```

The examples project runs `examples.demo` by default. To run another program, set its main class
in the command:

```sh
sbt '; set LocalProject("examplesNative") / Compile / mainClass := Some("examples.FanOut") ; examplesNative/run ; session clear'
```

If an sbt server is already running, it keeps that `set` and an old `build.sbt` until you run
`reload` (the `session clear` above removes the `set`).

Dependencies: munit and munit-cats-effect (tests only) for `ownership`, and cats-effect for
`examples`. The library itself has no dependencies.

## License

[MIT](LICENSE)
