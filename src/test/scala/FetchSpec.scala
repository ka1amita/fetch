package com.matejkala.readbehind

import cats.data.Nested
import cats.syntax.all.*

class FetchSpec extends munit.FunSuite:

  private class SourceMock[ID, R](data: Map[ID, R]) extends Source[ID, R]:
    var batchCallCount = 0
    var lastIdBatch: Set[ID] = Set.empty

    def fetchBatch(ids: Set[ID]): Map[ID, R] =
      batchCallCount += 1
      lastIdBatch = ids
      data.filter((id, _) => ids.contains(id))

  private val users = Map(
    1L -> User(1, "Alice"),
    2L -> User(2, "Bob"),
    3L -> User(3, "Carol"),
    4L -> User(4, "Dave"),
  )

  private val posts = Map(
    10L -> Post(10, 1L, "FP in Scala"),
    11L -> Post(11, 2L, "Effects"),
  )

  test("Pure returns its value") {
    val fetch = Fetch.Pure[String]("hello")

    val result = Fetch.run(fetch)

    assertEquals(result, "hello".some)
  }

  test("given record exists in the source then Request fetches and returns it in the result") {
    val userSrc = SourceMock(users)

    val fetch = Fetch.request[Long, User](1L, userSrc)

    val result = Fetch.run(fetch)

    assertEquals(result, User(1, "Alice").some)
    assertEquals(userSrc.batchCallCount, 1)
  }

  test("given record doesn't exist in the source then Request fetches and returns empty result") {
    val userSrc = SourceMock(users)

    val fetch = Fetch.request[Long, User](-1L, userSrc)

    val result = Fetch.run(fetch)

    assertEquals(result, none[User])
    assertEquals(userSrc.batchCallCount, 1)
  }

  test("given records exist in the source then the same dependent Requests are cached and return the result") {
    val userSrc = SourceMock(users.view.mapValues(_.some).toMap)

    val fetch = (Fetch.request[Long, Option[User]](1L, userSrc) product Fetch.request[Long, Option[User]](2L, userSrc))
      .flatMap(_ => Fetch.request[Long, Option[User]](1L, userSrc) product Fetch.request[Long, Option[User]](2L, userSrc))

    val result = Fetch.run(fetch)

    assertEquals(result, (User(1, "Alice").some, User(2, "Bob").some).some)
    assertEquals(userSrc.batchCallCount, 1)
  }

  test("given records don't exist in the source then the same dependent Requests are cached and return empty result") {
    val userSrc = SourceMock(users.view.mapValues(_.some).toMap + (-1L -> none[User]))

    val fetch = (Fetch.request[Long, Option[User]](1L, userSrc) product Fetch.request[Long, Option[User]](-1L, userSrc))
      .flatMap(_ => Fetch.request[Long, Option[User]](1L, userSrc) product Fetch.request[Long, Option[User]](-1L, userSrc))

    val result = Fetch.run(fetch)

    assertEquals(result, (User(1, "Alice").some, none[User]).some)
    assertEquals(userSrc.batchCallCount, 1)
  }

  test("single query with map transforms the result") {
    val userSrc = SourceMock(users)

    val fetch = Fetch.request[Long, User](2L, userSrc).map(_.name)

    val result = Fetch.run(fetch)

    assertEquals(result, "Bob".some)
    assertEquals(userSrc.batchCallCount, 1)
  }

  test("map2 batches two queries into one call") {
    val userSrc = SourceMock(users)

    val fetch = Fetch.map2(Fetch.request[Long, User](1L, userSrc), Fetch.request[Long, User](3L, userSrc))((_, _))

    val result = Fetch.run(fetch)

    assertEquals(result, (User(1, "Alice"), User(3, "Carol")).some)
    assertEquals(userSrc.batchCallCount, 1)
    assertEquals(userSrc.lastIdBatch, Set(1L, 3L))
  }

  test("product returns None when the left side misses") {
    val userSrc = SourceMock(users)

    val fetch = Fetch.request[Long, User](-1L, userSrc) product Fetch.request[Long, User](1L, userSrc)

    val result = Fetch.run(fetch)

    assertEquals(result, none)
  }

  test("product returns None when the right side misses") {
    val userSrc = SourceMock(users)

    val fetch = Fetch.request[Long, User](1L, userSrc) product Fetch.request[Long, User](-1L, userSrc)

    val result = Fetch.run(fetch)

    assertEquals(result, none)
  }

  test("product returns None when both sides miss") {
    val userSrc = SourceMock(users)

    val fetch = Fetch.request[Long, User](-1L, userSrc) product Fetch.request[Long, User](-2L, userSrc)

    val result = Fetch.run(fetch)

    assertEquals(result, none)
  }

  test("map2 combines two queries with a function into one call") {
    val src = SourceMock(users)

    val fetch = Fetch.map2(
      Fetch.request[Long, User](1L, src).map(_.name),
      Fetch.request[Long, User](2L, src).map(_.name),
    )(_ + " & " + _)

    val result = Fetch.run(fetch)

    assertEquals(result, "Alice & Bob".some)
    assertEquals(src.batchCallCount, 1)
  }

  test("map2 with Option-valued fetches delivers Option params to the combining function without short-circuiting and batches fetches") {
    val src = SourceMock(users.view.mapValues(_.some).toMap + (-1L -> none[User]))

    val fetch = Fetch.map2(
      Fetch.request[Long, Option[User]](1L, src),
      Fetch.request[Long, Option[User]](-1L, src),
    )((u1, u2) => (u1.map(_.name), u2.map(_.name)))

    val result = Fetch.run(fetch)

    assertEquals(result, ("Alice".some, none[String]).some)
    assertEquals(src.batchCallCount, 1)
  }

  test("sequence of queries issues exactly one batch call") {
    val src = SourceMock(users)

    val fetch = Fetch.sequence(List(1L, 2L, 3L, 4L).map(Fetch.request(_, src)))

    val result = Fetch.run(fetch)

    assertEquals(result, List(User(1, "Alice"), User(2, "Bob"), User(3, "Carol"), User(4, "Dave")).some)
    assertEquals(src.batchCallCount, 1)
  }

  test("sequence preserves the original list order") {
    val src = SourceMock(users)
    val ids = List(4L, 2L, 1L, 3L)

    val fetch = Fetch.sequence(ids.map(Fetch.request(_, src)))

    val result = Fetch.run(fetch)

    assertEquals(Nested(result).map(_.id).value, ids.some)
  }

  test("duplicate queries are deduplicated in the batch") {
    val src = SourceMock(users)

    val fetch = Fetch.sequence(List(1L, 1L).map(Fetch.request(_, src)))

    val result = Fetch.run(fetch)

    assertEquals(src.lastIdBatch, Set(1L))
    assertEquals(result, List.fill(2)(User(1, "Alice")).some)
  }

  test("mixed list with duplicates issues one call with unique ids") {
    val src = SourceMock(users)

    val fetch = Fetch.sequence(List(1L, 2L, 1L).map(Fetch.request(_, src)))

    Fetch.run(fetch)

    assertEquals(src.batchCallCount, 1)
    assertEquals(src.lastIdBatch, Set(1L, 2L))
  }

  test("flatMap requires two rounds: one for each sequential step") {
    val src = SourceMock(users)

    val fetch = Fetch.request[Long, User](1L, src).flatMap(u => Fetch.request[Long, User](u.id + 1, src))

    val result = Fetch.run(fetch)

    assertEquals(result, User(2, "Bob").some)
    assertEquals(src.batchCallCount, 2)
  }

  test("flatMap: independent fetches on each side are still batched within their round") {
    val src = SourceMock(users)

    val fetch =
      Fetch.map2(Fetch.request[Long, User](1L, src), Fetch.request[Long, User](2L, src))((u1, u2) => (u1.id + 1, u2.id + 1))
        .flatMap((id1, id2) =>
          Fetch.map2(Fetch.request[Long, User](id1, src), Fetch.request[Long, User](id2, src))((a, b) => List(a, b))
        )

    val result = Fetch.run(fetch)

    assertEquals(result, List(User(2, "Bob"), User(3, "Carol")).some)
    assertEquals(src.batchCallCount, 2)
  }

  test("chained flatMaps require one round per sequential step") {
    val src = SourceMock(users)

    val fetch =
      Fetch.request[Long, User](1L, src)
        .flatMap(u => Fetch.request[Long, User](u.id + 1, src))
        .flatMap(u => Fetch.request[Long, User](u.id + 1, src))

    val result = Fetch.run(fetch)

    assertEquals(result, User(3, "Carol").some)
    assertEquals(src.batchCallCount, 3)
  }

  test("flatMap after a Pure does not add an extra round") {
    val src = SourceMock(users)

    val fetch = Fetch.pure(2L).flatMap(id => Fetch.request[Long, User](id, src))

    val result = Fetch.run(fetch)

    assertEquals(result, User(2, "Bob").some)
    assertEquals(src.batchCallCount, 1)
  }

  test("mixing two entity types issues one batch per source in one round") {
    val userSrc = SourceMock(users)
    val postSrc = SourceMock(posts)

    val fetch = Fetch.map2(
      Fetch.request(1L, userSrc),
      Fetch.request(10L, postSrc),
    )((u, p) => s"${u.name} wrote '${p.title}'")

    val result = Fetch.run(fetch)

    assertEquals(result, "Alice wrote 'FP in Scala'".some)
    assertEquals(userSrc.batchCallCount, 1)
    assertEquals(postSrc.batchCallCount, 1)
  }

  test("sequence over mixed sources batches each source independently") {
    val userSrc = SourceMock(users)
    val postSrc = SourceMock(posts)

    val fetch = Fetch.map2(
      Fetch.sequence(List(1L, 2L).map(Fetch.request(_, userSrc))),
      Fetch.sequence(List(10L, 11L).map(Fetch.request(_, postSrc))),
    )((us, ps) => (us.map(_.name), ps.map(_.title)))

    val (names, titles) = Fetch.run(fetch).get

    assertEquals(names, List("Alice", "Bob"))
    assertEquals(titles, List("FP in Scala", "Effects"))
    assertEquals(userSrc.batchCallCount, 1)
    assertEquals(postSrc.batchCallCount, 1)
  }

  test("flatMap across entity types still batches within each round") {
    val userSrc = SourceMock(users)
    val postSrc = SourceMock(posts)

    val fetch = Fetch.request(10L, postSrc)
      .flatMap(_ => Fetch.request(1L, userSrc))
      .flatMap(_ => Fetch.request(11L, postSrc))
      .flatMap(_ => Fetch.request(2L, userSrc))

    val result = Fetch.run(fetch)

    assertEquals(result, User(2, "Bob").some)
    assertEquals(postSrc.batchCallCount, 2)
    assertEquals(userSrc.batchCallCount, 2)
  }
