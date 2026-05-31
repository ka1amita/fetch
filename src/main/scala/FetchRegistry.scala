package com.matejkala.readbehind

import scala.reflect.ClassTag

// ============================================================
// DataSourceRegistry
// ============================================================
//
// A type-indexed map: entity class → DataSource.
// Immutable — each register() returns a new instance.
// Typically built once and put in scope as a `given`.
//
// Usage:
//   given DataSourceRegistry = DataSourceRegistry()
//     .register[User](userSource)
//     .register[Post](postSource)

final class DataSourceRegistry private (
    private val map: Map[Class[?], DataSource[Any]]
):
  def this() = this(Map.empty)

  def register[E: ClassTag](source: DataSource[E]): DataSourceRegistry =
    new DataSourceRegistry(
      map + (summon[ClassTag[E]].runtimeClass -> source.asInstanceOf[DataSource[Any]])
    )

  // Internal: looked up by Class[?] at interpret time
  private[readbehind] def lookup(cls: Class[?]): DataSource[Any] =
    map.getOrElse(cls, throw IllegalStateException(s"No DataSource registered for $cls"))

// ============================================================
// FetchR[+A] — registry-aware variant of FetchM
// ============================================================
//
// Identical structure to FetchM, but Request[E] stores a
// ClassTag[E] instead of an explicit DataSource[E].
// The DataSource is resolved from the registry at interpret time.
//
// This decouples the fetch description from the infrastructure:
// the same FetchR tree can be interpreted against different
// registries (e.g. prod vs. test).

case class RequestR[E](id: Long, tag: ClassTag[E]):
  val entityClass: Class[?] = tag.runtimeClass

enum FetchR[+A]:
  case Pure(value: A)
  case Single[E](req: RequestR[E])                               extends FetchR[E]
  case Mapped[B, +A](fetch: FetchR[B], f: B => A)               extends FetchR[A]
  case Zipped[B, C, +A](left: FetchR[B], right: FetchR[C], f: (B, C) => A) extends FetchR[A]
  case FlatMapped[B, +A](fetch: FetchR[B], f: B => FetchR[A])   extends FetchR[A]

object FetchR:

  // Smart constructor: entity type E is captured as a ClassTag,
  // no DataSource needed at call site.
  def single[E: ClassTag](id: Long): FetchR[E] =
    FetchR.Single(RequestR(id, summon[ClassTag[E]]))

  extension [A](fa: FetchR[A])
    def map[B](f: A => B): FetchR[B]            = FetchR.Mapped(fa, f)
    def flatMap[B](f: A => FetchR[B]): FetchR[B] = FetchR.FlatMapped(fa, f)

  def map2[A, B, C](fa: FetchR[A], fb: FetchR[B])(f: (A, B) => C): FetchR[C] =
    FetchR.Zipped(fa, fb, f)

  def sequence[A](fetches: List[FetchR[A]]): FetchR[List[A]] =
    fetches.foldRight(FetchR.Pure(List.empty[A]))(
      (fa, acc) => map2(fa, acc)(_ :: _)
    )

// ============================================================
// FetchRInterpreter
// ============================================================
//
// Same round-based loop as FetchMInterpreter, but the cache is
// keyed by Class[?] (resolved via DataSourceRegistry) rather
// than by DataSource instance.
//
// Each round:
//   pending → group by entity class → one fetchBatch per class
//   → advance → repeat until Pure

object FetchRInterpreter:

  private type Cache = Map[Class[?], Map[Long, Any]]

  // Collect (id, entityClass) pairs visible at the current frontier
  private def pending[A](fetch: FetchR[A]): List[(Long, Class[?])] = fetch match
    case FetchR.Pure(_)           => Nil
    case FetchR.Single(req)       => List((req.id, req.entityClass))
    case FetchR.Mapped(fa, _)     => pending(fa)
    case FetchR.Zipped(fa, fb, _) => pending(fa) ++ pending(fb)
    case FetchR.FlatMapped(fa, _) => pending(fa)

  // Substitute results from the cache; simplify as far as possible
  private def advance[A](fetch: FetchR[A], cache: Cache): FetchR[A] = fetch match
    case FetchR.Pure(a)           => FetchR.Pure(a)
    case FetchR.Single(req)       => FetchR.Pure(cache(req.entityClass)(req.id).asInstanceOf[A])
    case FetchR.Mapped(fa, f)     =>
      advance(fa, cache) match
        case FetchR.Pure(a) => FetchR.Pure(f(a))
        case adv            => FetchR.Mapped(adv, f)
    case FetchR.Zipped(fa, fb, f) =>
      (advance(fa, cache), advance(fb, cache)) match
        case (FetchR.Pure(a), FetchR.Pure(b)) => FetchR.Pure(f(a, b))
        case (advA, advB)                     => FetchR.Zipped(advA, advB, f)
    case FetchR.FlatMapped(fa, f) =>
      advance(fa, cache) match
        case FetchR.Pure(a) => f(a)
        case adv            => FetchR.FlatMapped(adv, f)

  // Build the per-round cache: one fetchBatch call per entity class
  private def buildCache(
      reqs: List[(Long, Class[?])],
      reg: DataSourceRegistry
  ): Cache =
    reqs
      .groupBy(_._2)
      .map { (cls, clsReqs) =>
        val source  = reg.lookup(cls)
        val ids     = clsReqs.map(_._1).toSet
        cls -> source.fetchBatch(ids)
      }

  // Round-based loop.  `reg` is captured once from the outer given;
  // the inner `loop` is tail-recursive with no extra args.
  def interpret[A](fetch: FetchR[A])(using reg: DataSourceRegistry): A =
    def loop(current: FetchR[A]): A = current match
      case FetchR.Pure(a) => a
      case f =>
        val cache = buildCache(pending(f), reg)
        loop(advance(f, cache))
    loop(fetch)
