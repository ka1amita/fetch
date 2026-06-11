package com.matejkala.readbehind

import cats.Monad
import cats.syntax.all.*

trait Source[ID, +R]:
  def fetchBatch(ids: Set[ID]): Map[ID, R]

enum Fetch[+R]:
  case Pure[+A](value: A) extends Fetch[A]
  case Empty extends Fetch[Nothing]
  case Request[ID, +A](id: ID, src: Source[ID, A]) extends Fetch[A]
  case Mapped[B, +A](fetch: Fetch[B], f: B => A) extends Fetch[A]
  case Zipped[B, C, +A](left: Fetch[B], right: Fetch[C], f: (B, C) => A) extends Fetch[A]
  case FlatMapped[B, +A](fetch: Fetch[B], f: B => Fetch[A]) extends Fetch[A]

object Fetch:

  def pure[A](value: A): Fetch[A] = Pure(value)

  def empty[A](): Fetch[A] = Empty

  def request[ID, A](id: ID, source: Source[ID, A]): Fetch[A] = Request(id, source)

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
    case Fetch.Request(id, src) => List(PendingRequest(id, src.asInstanceOf[Source[Any, Any]]))
    case Fetch.Mapped(fa, _) => pending(fa)
    case Fetch.Zipped(fa, fb, _) => pending(fa) ++ pending(fb)
    case Fetch.FlatMapped(fa, _) => pending(fa)

  private type Cache = Map[Source[Any, Any], Map[Any, Any]]

  private def advance[A](fetch: Fetch[A], cache: Cache): Fetch[A] = fetch match
    case Fetch.Pure(a) => Fetch.Pure(a)
    case Fetch.Empty => Fetch.Empty
    case Fetch.Request(id, src) =>
      cache.get(src.asInstanceOf[Source[Any, Any]]).flatMap(_.get(id)) match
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
          cache.get(req.src).exists(_.contains(req.id))
        }
        val newCache: Cache = newReqs
          .groupBy(_.src)
          .map { (src, reqsForSrc) =>
            val ids = reqsForSrc.map(_.id).toSet
            val results = src.fetchBatch(ids)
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

  private case class PendingRequest(id: Any, src: Source[Any, Any])
