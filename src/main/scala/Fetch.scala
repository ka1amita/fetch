package com.matejkala.readbehind

import cats.Monad
import cats.syntax.all.*

trait IndexedSource[K, +V]:
  def indexedRecords(keys: Set[K]): Map[K, V]

object IndexedSource:
  def of[K, V](f: Iterable[K] => Iterable[V])(kf: V => Option[K]): IndexedSource[K, V] =
    (keys: Set[K]) => f(keys).flatMap { r => kf(r).map(_ -> r).toList }.toMap

  def of2[K1, K2, V](f: (Iterable[K1], Iterable[K2]) => Iterable[V])(k1f: V => Option[K1], k2f: V => Option[K2])
  : IndexedSource[OneOf2[K1, K2], V] =
    (keys: Set[OneOf2[K1, K2]]) =>
    val keys1 = keys.collect { case OneOf2.First(k) => k }
    val keys2 = keys.collect { case OneOf2.Second(k) => k }
    f(keys1, keys2).flatMap { r =>
      k1f(r).map(OneOf2.First(_) -> r).toList
        ++ k2f(r).map(OneOf2.Second(_) -> r).toList
    }.toMap

  def of3[K1, K2, K3, V](f: (Iterable[K1], Iterable[K2], Iterable[K3]) => Iterable[V])(k1f: V => Option[K1],
    k2f: V => Option[K2], k3f: V => Option[K3]): IndexedSource[OneOf3[K1, K2, K3], V] =
    (keys: Set[OneOf3[K1, K2, K3]]) =>
    val keys1 = keys.collect { case OneOf3.First(k) => k }
    val keys2 = keys.collect { case OneOf3.Second(k) => k }
    val keys3 = keys.collect { case OneOf3.Third(k) => k }
    f(keys1, keys2, keys3).flatMap { r =>
      k1f(r).map(OneOf3.First(_) -> r).toList
        ++ k2f(r).map(OneOf3.Second(_) -> r).toList
        ++ k3f(r).map(OneOf3.Third(_) -> r).toList
    }.toMap

enum OneOf2[+K1, +K2]:
  case First(value: K1)
  case Second(value: K2)

enum OneOf3[+K1, +K2, +K3]:
  case First(value: K1)
  case Second(value: K2)
  case Third(value: K3)

enum OneOf4[+K1, +K2, +K3, +K4]:
  case First(value: K1)
  case Second(value: K2)
  case Third(value: K3)
  case Forth(value: K4)

enum Fetch[+V]:
  case Pure[+A](value: A) extends Fetch[A]
  case Empty extends Fetch[Nothing]
  case Request[K, +A](key: K, src: IndexedSource[K, A]) extends Fetch[A]
  case Mapped[B, +A](fetch: Fetch[B], f: B => A) extends Fetch[A]
  case Zipped[B, C, +A](left: Fetch[B], right: Fetch[C], f: (B, C) => A) extends Fetch[A]
  case FlatMapped[B, +A](fetch: Fetch[B], f: B => Fetch[A]) extends Fetch[A]

object Fetch:

  def pure[A](value: A): Fetch[A] = Pure(value)

  def empty[A](): Fetch[A] = Empty

  def request[K, A](key: K, source: IndexedSource[K, A]): Fetch[A] = Request(key, source)

  extension [A](fa: Fetch[A])
    def map[B](f: A => B): Fetch[B] = Mapped(fa, f)

    def flatMap[B](f: A => Fetch[B]): Fetch[B] = FlatMapped(fa, f)

  def map2[A, B, C](fa: Fetch[A], fb: Fetch[B])(f: (A, B) => C): Fetch[C] = Zipped(fa, fb, f)

  def sequence[A](fetches: List[Fetch[A]]): Fetch[List[A]] =
    fetches.foldRight(Pure(List.empty[A]))(
      (fa, acc) => map2(fa, acc)(_ :: _)
    )

  given Monad[Fetch] with
    def pure[A](a: A): Fetch[A] = Pure(a)

    override def map[A, B](fa: Fetch[A])(f: A => B): Fetch[B] = Mapped(fa, f)

    override def product[A, B](fa: Fetch[A], fb: Fetch[B]): Fetch[(A, B)] = Zipped(fa, fb, (_, _))

    def flatMap[A, B](fa: Fetch[A])(f: A => Fetch[B]): Fetch[B] = FlatMapped(fa, f)

    def tailRecM[A, B](a: A)(f: A => Fetch[Either[A, B]]): Fetch[B] =
      flatMap(f(a)) {
        case Right(b) => pure(b)
        case Left(nextA) => tailRecM(nextA)(f)
      }

  private def pending[A](fetch: Fetch[A]): List[PendingRequest] = fetch match
    case Fetch.Pure(_) => Nil
    case Fetch.Empty => Nil
    case Fetch.Request(key, src) => List(PendingRequest(key, src.asInstanceOf[IndexedSource[Any, Any]]))
    case Fetch.Mapped(fa, _) => pending(fa)
    case Fetch.Zipped(fa, fb, _) => pending(fa) ++ pending(fb)
    case Fetch.FlatMapped(fa, _) => pending(fa)

  private type Cache = Map[IndexedSource[Any, Any], Map[Any, Any]]

  private def advance[A](fetch: Fetch[A], cache: Cache): Fetch[A] = fetch match
    case Fetch.Pure(a) => Fetch.Pure(a)
    case Fetch.Empty => Fetch.Empty
    case Fetch.Request(key, src) =>
      cache.get(src.asInstanceOf[IndexedSource[Any, Any]]).flatMap(_.get(key)) match
        case Some(hit) => Fetch.Pure(hit.asInstanceOf[A])
        case None => Fetch.Empty
    case Fetch.Mapped(fa, f) =>
      advance(fa, cache) match
        case Fetch.Pure(a) => Fetch.Pure(f(a))
        case Fetch.Empty => Fetch.Empty
        case adv => Fetch.Mapped(adv, f)
    case Fetch.Zipped(fa, fb, f) =>
      (advance(fa, cache), advance(fb, cache)) match
        case (Fetch.Pure(a), Fetch.Pure(b)) => Fetch.Pure(f(a, b))
        case (Fetch.Empty, _) | (_, Fetch.Empty) => Fetch.Empty
        case (advA, advB) => Fetch.Zipped(advA, advB, f)
    case Fetch.FlatMapped(fa, f) =>
      advance(fa, cache) match
        case Fetch.Pure(a) => f(a)
        case Fetch.Empty => Fetch.Empty
        case adv => Fetch.FlatMapped(adv, f)

  def run[A](fetch: Fetch[A]): Option[A] =
    @annotation.tailrec
    def loop(fetch: Fetch[A], cache: Cache): Option[A] = fetch match
      case Fetch.Pure(a) => a.some
      case Fetch.Empty => None
      case _ =>
        val reqs = pending(fetch)
        val newReqs = reqs.filterNot { req =>
          cache.get(req.src).exists(_.contains(req.key))
        }
        val newCache: Cache = newReqs
          .groupBy(_.src)
          .map { (src, reqsForSrc) =>
            val keys = reqsForSrc.map(_.key).toSet
            val results = src.indexedRecords(keys)
            src -> results
          }
        val mergedCache = newCache.foldLeft(cache) { case (acc, (src, reqsForSrc)) =>
          acc.updatedWith(src) {
            case Some(existing) => Some(existing ++ reqsForSrc)
            case None => Some(reqsForSrc)
          }
        }
        loop(advance(fetch, mergedCache), mergedCache)

    loop(fetch, Map.empty)

  private case class PendingRequest(key: Any, src: IndexedSource[Any, Any])
