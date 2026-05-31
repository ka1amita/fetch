package com.matejkala.readbehind

import FetchInterpreter.*

class FetchSpec extends munit.FunSuite:

  // ----------------------------------------------------------------
  // Mock DataSource — backed by a Map, counts how many times
  // fetchBatch was called so tests can assert batching behaviour.
  // ----------------------------------------------------------------
  class DataSourceMock[E](data: Map[Long, E]) extends DataSource[E]:
    var batchCallCount = 0
    var lastBatchIds: Set[Long] = Set.empty
    var batchedIds: List[Set[Long]] = List.empty

    def fetchBatch(ids: Set[Long]): Map[Long, E] =
      batchCallCount += 1
      lastBatchIds = ids
      batchedIds = ids :: batchedIds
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

  // ----------------------------------------------------------------
  // Pure — no DB call at all
  // ----------------------------------------------------------------

  test("Pure returns its value without touching the DataSource") {
    val source = DataSourceMock(users)
    val result = interpret(Fetch.Pure[User, String]("hello"))(source)
    assertEquals(result, "hello")
    assertEquals(source.batchCallCount, 0)
  }

  // ----------------------------------------------------------------
  // Single — one leaf, one batch call
  // ----------------------------------------------------------------

  test("single query fetches once") {
    val userSource = DataSourceMock(users)
    val result = interpret(Fetch.single[User](1L))(userSource)
    assertEquals(result, User(1, "Alice"))
    assertEquals(userSource.batchCallCount, 1)
  }

  test("single query with map transforms the result") {
    val source = DataSourceMock(users)
    val result = interpret(Fetch.single[User](2L).map(_.name))(source)
    assertEquals(result, "Bob")
    assertEquals(source.batchCallCount, 1)
  }

  // ----------------------------------------------------------------
  // zip / map2 — two independent fetches → ONE batch call
  // ----------------------------------------------------------------

  test("zip batches two queries into one call") {
    val source = DataSourceMock(users)
    val query = Fetch.single[User](1L) zip Fetch.single[User](3L)
    val result = interpret(query)(source)

    assertEquals(result, (User(1, "Alice"), User(3, "Carol")))
    assertEquals(source.batchCallCount, 1)
    assertEquals(source.lastBatchIds, Set(1L, 3L))
  }

  test("map2 combines two queries with a function into one call") {
    val source = DataSourceMock(users)
    val fetch = Fetch.map2(
      Fetch.single[User](1L).map(_.name),
      Fetch.single[User](2L).map(_.name),
    )(_ + " & " + _)
    val result = interpret(fetch)(source)

    assertEquals(result, "Alice & Bob")
    assertEquals(source.batchCallCount, 1)
  }

  // ----------------------------------------------------------------
  // sequence — N fetches → ONE batch call
  // ----------------------------------------------------------------

  test("sequence of queries issues exactly one batch call") {
    val source = DataSourceMock(users)
    val fetch = Fetch.sequence(
      List(1L, 2L, 3L, 4L).map(Fetch.single[User])
    )
    val result = interpret(fetch)(source)

    assertEquals(result, List(User(1, "Alice"), User(2, "Bob"), User(3, "Carol"), User(4, "Dave")))
    assertEquals(source.batchCallCount, 1)
  }

  test("sequence preserves the original list order") {
    val source = DataSourceMock(users)
    val ids = List(4L, 2L, 1L, 3L)
    val result = interpret(Fetch.sequence(
      ids.map(Fetch.single[User])
    ))(source)

    assertEquals(result.map(_.id), ids)
  }

  // ----------------------------------------------------------------
  // Deduplication — same ID requested N times → fetched once
  // ----------------------------------------------------------------

  test("duplicate queries are deduplicated in the batch") {
    val source = DataSourceMock(users)
    // id 1 appears multiple times in the list
    val fetch = Fetch.sequence(
      List(1L, 1L).map(Fetch.single[User])
    )
    val result = interpret(fetch)(source)

    assertEquals(source.lastBatchIds, Set(1L))
    assertEquals(result, List.fill(2)(User(1, "Alice")))
  }

  test("mixed list with duplicates issues one call with unique ids") {
    val source = DataSourceMock(users)
    val fetch = Fetch.sequence(
      List(1L, 2L, 1L).map(Fetch.single[User])
    )
    interpret(fetch)(source)

    assertEquals(source.batchCallCount, 1)
    assertEquals(source.lastBatchIds, Set(1L, 2L))
  }

  // ----------------------------------------------------------------
  // pending — pure tree inspection, no DB calls
  // ----------------------------------------------------------------

  test("pending collects the exact set of ids without executing") {
    val fetch = Fetch.sequence(List(1L, 2L, 3L).map(Fetch.single[User]))
    assertEquals(pending(fetch), Set(1L, 2L, 3L))
  }

  test("pending on Pure is empty") {
    assertEquals(pending(Fetch.Pure[User, Int](42)), Set.empty[Long])
  }

  // ----------------------------------------------------------------
  // FlatMapped — sequential dependency forces multiple rounds
  // ----------------------------------------------------------------

  test("flatMap requires two rounds: one for each sequential step") {
    val source = DataSourceMock(users)
    // Fetch user 1, then fetch the user whose id = first user's id + 1
    val fetch = Fetch.single[User](1L).flatMap(u => Fetch.single[User](u.id + 1))
    val result = interpret(fetch)(source)

    assertEquals(result, User(2, "Bob"))
    assertEquals(source.batchCallCount, 2)
  }

  test("flatMap: independent fetches on each side are still batched within their round") {
    val source = DataSourceMock(users)
    // Round 1: fetch users 1 and 2 in one batch
    // Round 2: fetch users 2 and 3 in one batch (ids derived from round-1 results)
    val fetch =
      Fetch.map2(Fetch.single[User](1L), Fetch.single[User](2L))((u1, u2) => (u1.id + 1, u2.id + 1))
        .flatMap((id1, id2) =>
          Fetch.map2(Fetch.single[User](id1), Fetch.single[User](id2))((a, b) => List(a, b))
        )
    val result = interpret(fetch)(source)

    assertEquals(result, List(User(2, "Bob"), User(3, "Carol")))
    assertEquals(source.batchCallCount, 2)
  }

  test("chained flatMaps require one round per sequential step") {
    val source = DataSourceMock(users)
    // Three steps chained: user 1 → user 2 → user 3
    val fetch =
      Fetch.single[User](1L)
        .flatMap(u => Fetch.single[User](u.id + 1))
        .flatMap(u => Fetch.single[User](u.id + 1))
    val result = interpret(fetch)(source)

    assertEquals(result, User(3, "Carol"))
    assertEquals(source.batchCallCount, 3)
  }

  test("flatMap after a Pure does not add an extra round") {
    val source = DataSourceMock(users)
    val fetch = Fetch.Pure[User, Long](2L).flatMap(id => Fetch.single[User](id))
    val result = interpret(fetch)(source)

    assertEquals(result, User(2, "Bob"))
    assertEquals(source.batchCallCount, 1)
  }

  // ----------------------------------------------------------------
  // Step 10 — Multiple entity types (FetchM)
  // ----------------------------------------------------------------

  class UserSourceMock(data: Map[Long, User]) extends DataSource[User]:
    var callCount = 0

    def fetchBatch(ids: Set[Long]): Map[Long, User] =
      callCount += 1
      data.filter((id, _) => ids.contains(id))

  class PostSourceMock(data: Map[Long, Post]) extends DataSource[Post]:
    var callCount = 0

    def fetchBatch(ids: Set[Long]): Map[Long, Post] =
      callCount += 1
      data.filter((id, _) => ids.contains(id))

  test("FetchM: mixing two entity types issues one batch per source in one round") {
    val userSrc = UserSourceMock(users)
    val postSrc = PostSourceMock(posts)

    val fetch = FetchM.map2(
      FetchM.single(1L, userSrc),
      FetchM.single(10L, postSrc),
    )((u, p) => s"${u.name} wrote '${p.title}'")

    val result = FetchMInterpreter.interpret(fetch)

    assertEquals(result, "Alice wrote 'FP in Scala'")
    assertEquals(userSrc.callCount, 1) // one batch to users
    assertEquals(postSrc.callCount, 1) // one batch to posts — in the SAME round
  }

  test("FetchM: sequence over mixed sources batches each source independently") {
    val userSrc = UserSourceMock(users)
    val postSrc = PostSourceMock(posts)

    // Load two users and two posts all in one round
    val fetch = FetchM.map2(
      FetchM.sequence(List(1L, 2L).map(FetchM.single(_, userSrc))),
      FetchM.sequence(List(10L, 11L).map(FetchM.single(_, postSrc))),
    )((us, ps) => (us.map(_.name), ps.map(_.title)))

    val (names, titles) = FetchMInterpreter.interpret(fetch)

    assertEquals(names, List("Alice", "Bob"))
    assertEquals(titles, List("FP in Scala", "Effects"))
    assertEquals(userSrc.callCount, 1)
    assertEquals(postSrc.callCount, 1)
  }

  test("FetchM: flatMap across entity types still batches within each round") {
    val userSrc = UserSourceMock(users)
    val postSrc = PostSourceMock(posts)

    // Round 1: fetch post 10
    // Round 2: fetch the post's author (a User) — id comes from round 1
    val fetch = FetchM.single(10L, postSrc)
      .flatMap(post => FetchM.single(1L, userSrc))
      .flatMap(post => FetchM.single(11L, postSrc))
      .flatMap(post => FetchM.single(2L, userSrc))

    val result = FetchMInterpreter.interpret(fetch)

    assertEquals(result, User(2, "Bob"))
    assertEquals(postSrc.callCount, 2)
    assertEquals(userSrc.callCount, 2)
  }
