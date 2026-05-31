package com.matejkala.readbehind

// ============================================================
// The N+1 Problem
// ============================================================
//
// Naive approach when loading post authors:
//
//   val posts   = db.allPosts()
//   val authors = posts.map(p => db.userById(p.authorId))
//                                  ^^^^^^^^^^^^^^^^^^^
//                                  one query per post = N+1 queries
//
// Goal: issue exactly 2 queries —
//   SELECT * FROM posts
//   SELECT * FROM users WHERE id IN (1, 2, 3, ...)
//
// Strategy: instead of executing fetches immediately, build a
// *description* of what we want, collect all IDs up front,
// issue one batch query, then run the description against results.
// ============================================================


// ============================================================
// Step 1 — The Data Type
// ============================================================
//
// Fetch[E, A] describes a computation that:
//   • may look up entities of type E by Long ID
//   • ultimately produces a value of type A
//
// Two constructors to start:
//   Pure   — we already have a result, no DB needed
//   Single — "I want the entity with this id" (a leaf in the tree)
//
// Nothing executes yet. This is just a description.

enum Fetch[E, +A]:
  case Pure(value: A)
  case Single(id: Long) extends Fetch[E, E] // fetching an E returns an E

  // ============================================================
  // Step 2 — Functor
  // ============================================================
  //
  // Mapped[E, B, A] stores:
  //   • an inner Fetch[E, B] — what to compute first
  //   • a function  B => A   — how to transform its result
  //
  // map doesn't run anything; it just wraps the tree one level deeper.
  // The interpreter will apply f when it evaluates this node.

  case Mapped[E, B, +A](fetch: Fetch[E, B], f: B => A) extends Fetch[E, A]

  // ============================================================
  // Step 3 — Applicative
  // ============================================================
  //
  // Zipped[E, B, C, A] holds:
  //   • left  : Fetch[E, B]    — first independent computation
  //   • right : Fetch[E, C]    — second independent computation
  //   • f     : (B, C) => A    — how to combine their results
  //
  // KEY INSIGHT: left and right have NO data dependency between them.
  // The interpreter can traverse both sides, collect ALL their IDs,
  // and issue a single batch query — then combine the results with f.
  //
  // Contrast with FlatMapped (Monad, Step 7): the second computation
  // depends on the RESULT of the first, so you can't know its IDs
  // until you've already run the first. That breaks batching.

  case Zipped[E, B, C, +A](left: Fetch[E, B], right: Fetch[E, C], f: (B, C) => A) extends Fetch[E, A]

  // ============================================================
  // Step 9 — Monad (flatMap / FlatMapped)
  // ============================================================
  //
  // FlatMapped[E, B, A] stores:
  //   • fetch : Fetch[E, B]      — the first computation
  //   • f     : B => Fetch[E, A] — produces the NEXT computation
  //                                from the RESULT of the first
  //
  // Because f is a function, the interpreter cannot inspect the
  // second computation until it has a B in hand — i.e., until the
  // first round of fetching is complete.  This means FlatMapped
  // always requires AT LEAST two rounds of batching.
  //
  // Everything reachable without crossing a FlatMapped boundary
  // is still batched together in one round.

  case FlatMapped[E, B, +A](fetch: Fetch[E, B], f: B => Fetch[E, A]) extends Fetch[E, A]

object Fetch:

  // Smart constructor — supply both type params explicitly so the compiler
  // doesn't have to infer them from just a Long argument.
  def single[E](id: Long): Fetch[E, E] = Fetch.Single[E, E](id)

  extension [E, A](fa: Fetch[E, A])
    def map[B](f: A => B): Fetch[E, B] = Fetch.Mapped(fa, f)

    // zip pairs fa with fb — their IDs can all be batched together
    infix def zip[B](fb: Fetch[E, B]): Fetch[E, (A, B)] =
      Fetch.Zipped(fa, fb, (a, b) => (a, b))

    // flatMap sequences computations — the second fetch is UNKNOWN until
    // the first completes, so it always forces a new batching round.
    def flatMap[B](f: A => Fetch[E, B]): Fetch[E, B] = Fetch.FlatMapped(fa, f)

  // map2: combine two independent fetches with a function
  def map2[E, A, B, C](fa: Fetch[E, A], fb: Fetch[E, B])(f: (A, B) => C): Fetch[E, C] =
    Fetch.Zipped(fa, fb, f)

  // ============================================================
  // Step 4 — sequence
  // ============================================================
  //
  // sequence turns List[Fetch[E, A]] into Fetch[E, List[A]].
  //
  // It folds the list with map2, building one Zipped tree:
  //
  //   sequence([f1, f2, f3])
  //   = map2(f1, map2(f2, map2(f3, Pure(Nil))))
  //   = Zipped(f1, Zipped(f2, Zipped(f3, Pure(Nil))))
  //
  // Every leaf in that tree is a Single(id). Because the whole
  // thing is built from Zipped (not FlatMapped), there are NO
  // sequential dependencies. The interpreter can walk the entire
  // tree, harvest every id, and issue ONE batch query.
  //
  // Note: we use foldRight so the list order is preserved.

  def sequence[E, A](fetches: List[Fetch[E, A]]): Fetch[E, List[A]] =
    fetches.foldRight(Fetch.Pure(List.empty[A]))(
      (fa, acc) => map2(fa, acc)(_ :: _)
    )

// ============================================================
// Step 5 — DataSource + pending  (Phase 1 of the interpreter)
// ============================================================
//
// DataSource[E] is the only thing that knows how to hit the DB.
// It takes a Set of IDs and returns a Map of results — one query.

trait DataSource[E]:
  def fetchBatch(ids: Set[Long]): Map[Long, E]

object FetchInterpreter:

  // Phase 1 (per round): collect IDs visible at the current frontier.
  // For FlatMapped we can only see the LEFT side — the right side is a
  // function (B => Fetch) that is opaque until the left side resolves.
  def pending[E, A](fetch: Fetch[E, A]): Set[Long] = fetch match
    case Fetch.Pure(_) => Set.empty
    case Fetch.Single(id) => Set(id)
    case Fetch.Mapped(fa, _) => pending(fa)
    case Fetch.Zipped(fa, fb, _) => pending(fa) ++ pending(fb)
    case Fetch.FlatMapped(fa, _) => pending(fa) // right side not yet visible

  // ============================================================
  // Step 6 — advance  (Phase 3 of each round)
  // ============================================================
  //
  // advance substitutes results from the cache into the tree.
  // It simplifies as much as possible:
  //   • Single(id)        → Pure(cache(id))
  //   • Mapped/Zipped     → Pure(result)  if all children resolved
  //   • FlatMapped(fa, f) → if fa resolves to Pure(a), apply f(a)
  //                         to get the NEXT fetch (may still be blocked)
  //
  // Returns a new (simpler) Fetch — either Pure or still blocked.

  def advance[E, A](fetch: Fetch[E, A], cache: Map[Long, E]): Fetch[E, A] = fetch match
    case Fetch.Pure(a) => Fetch.Pure(a)
    case Fetch.Single(id) => Fetch.Pure(cache(id))
    case Fetch.Mapped(fa, f) =>
      advance(fa, cache) match
        case Fetch.Pure(a) => Fetch.Pure(f(a))
        case advanced => Fetch.Mapped(advanced, f)
    case Fetch.Zipped(fa, fb, f) =>
      (advance(fa, cache), advance(fb, cache)) match
        case (Fetch.Pure(a), Fetch.Pure(b)) => Fetch.Pure(f(a, b))
        case (advA, advB) => Fetch.Zipped(advA, advB, f)
    case Fetch.FlatMapped(fa, f) =>
      advance(fa, cache) match
        case Fetch.Pure(a) => f(a) // first part done → unfold next fetch
        case advanced => Fetch.FlatMapped(advanced, f)

  // ============================================================
  // Step 7 — interpret  (the round-based loop)
  // ============================================================
  //
  // Each round:
  //   pending  →  one fetchBatch  →  advance  →  repeat
  //
  // The loop terminates when the tree collapses to Pure(a).
  //
  // For the pure-Applicative fragment (no FlatMapped), this is
  // still exactly ONE round — same as before.
  // Each FlatMapped boundary adds at minimum one extra round.

  @annotation.tailrec
  def interpret[E, A](fetch: Fetch[E, A])(source: DataSource[E]): A = fetch match
    case Fetch.Pure(a) => a
    case _ =>
      val ids = pending(fetch)
      val cache = if ids.isEmpty then Map.empty else source.fetchBatch(ids)
      interpret(advance(fetch, cache))(source)

// Domain used across tests and production code
case class User(id: Long, name: String)

case class Post(id: Long, authorId: Long, title: String)

// ============================================================
// Step 10 — Multiple entity types
// ============================================================
//
// Fetch[E, A] forces one DataSource for the whole computation.
// To mix e.g. User and Post fetches in one tree we need each
// Single node to carry its OWN DataSource.  We drop the E type
// param from Fetch entirely and embed it inside a typed Request.
//
//   Request[E] = (id: Long, source: DataSource[E])
//
// Fetch[+A] is now a single-parameter ADT.  The interpreter
// groups pending requests by DataSource identity and fires
// one batch per distinct source per round.

case class Request[E](id: Long, source: DataSource[E])

enum FetchM[+A]:
  case Pure(value: A)
  case Single[E](req: Request[E]) extends FetchM[E]
  case Mapped[B, +A](fetch: FetchM[B], f: B => A) extends FetchM[A]
  case Zipped[B, C, +A](left: FetchM[B], right: FetchM[C], f: (B, C) => A) extends FetchM[A]
  case FlatMapped[B, +A](fetch: FetchM[B], f: B => FetchM[A]) extends FetchM[A]

object FetchM:
  def single[E](id: Long, source: DataSource[E]): FetchM[E] =
    FetchM.Single(Request(id, source))

  extension [A](fa: FetchM[A])
    def map[B](f: A => B): FetchM[B] = FetchM.Mapped(fa, f)
    def flatMap[B](f: A => FetchM[B]): FetchM[B] = FetchM.FlatMapped(fa, f)

  def map2[A, B, C](fa: FetchM[A], fb: FetchM[B])(f: (A, B) => C): FetchM[C] =
    FetchM.Zipped(fa, fb, f)

  def sequence[A](fetches: List[FetchM[A]]): FetchM[List[A]] =
    fetches.foldRight(FetchM.Pure(List.empty[A]))(
      (fa, acc) => map2(fa, acc)(_ :: _)
    )

object FetchMInterpreter:

  // A single pending request with its DataSource erased to Any
  // so they can be stored in a homogeneous list.
  private case class PendingReq(id: Long, source: DataSource[Any])

  private def pending[A](fetch: FetchM[A]): List[PendingReq] = fetch match
    case FetchM.Pure(_) => Nil
    case FetchM.Single(req) => List(PendingReq(req.id, req.source.asInstanceOf[DataSource[Any]]))
    case FetchM.Mapped(fa, _) => pending(fa)
    case FetchM.Zipped(fa, fb, _) => pending(fa) ++ pending(fb)
    case FetchM.FlatMapped(fa, _) => pending(fa)

  // Cache: DataSource identity → (id → result)
  private type Cache = Map[DataSource[Any], Map[Long, Any]]

  private def advance[A](fetch: FetchM[A], cache: Cache): FetchM[A] = fetch match
    case FetchM.Pure(a) => FetchM.Pure(a)
    case FetchM.Single(req) =>
      val src = req.source.asInstanceOf[DataSource[Any]]
      FetchM.Pure(cache(src)(req.id).asInstanceOf[A])
    case FetchM.Mapped(fa, f) =>
      advance(fa, cache) match
        case FetchM.Pure(a) => FetchM.Pure(f(a))
        case adv => FetchM.Mapped(adv, f)
    case FetchM.Zipped(fa, fb, f) =>
      (advance(fa, cache), advance(fb, cache)) match
        case (FetchM.Pure(a), FetchM.Pure(b)) => FetchM.Pure(f(a, b))
        case (advA, advB) => FetchM.Zipped(advA, advB, f)
    case FetchM.FlatMapped(fa, f) =>
      advance(fa, cache) match
        case FetchM.Pure(a) => f(a)
        case adv => FetchM.FlatMapped(adv, f)

  @annotation.tailrec
  def interpret[A](fetch: FetchM[A]): A = fetch match
    case FetchM.Pure(a) => a
    case _ =>
      // Group pending requests by DataSource, fire one batch per source
      val reqs = pending(fetch)
      val cache: Cache = reqs
        .groupBy(_.source)
        .map { (src, reqsForSrc) =>
          val ids = reqsForSrc.map(_.id).toSet
          val results = src.fetchBatch(ids)
          src -> results
        }
      interpret(advance(fetch, cache))