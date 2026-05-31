package com.matejkala.readbehind

import FetchRInterpreter.interpret

class FetchRegistrySpec extends munit.FunSuite:

  // ----------------------------------------------------------------
  // Fake sources — same pattern as FetchSpec: Map + call counter
  // ----------------------------------------------------------------
  class CountingSource[E](data: Map[Long, E]) extends DataSource[E]:
    var callCount                = 0
    var lastBatchIds: Set[Long]  = Set.empty
    def fetchBatch(ids: Set[Long]): Map[Long, E] =
      callCount += 1
      lastBatchIds = ids
      data.filter((id, _) => ids.contains(id))

  val userDb = Map(
    1L -> User(1, "Alice"),
    2L -> User(2, "Bob"),
    3L -> User(3, "Carol"),
  )
  val postDb = Map(
    10L -> Post(10, 1L, "FP in Scala"),
    11L -> Post(11, 2L, "Effects"),
    12L -> Post(12, 3L, "Monads"),
  )

  // ----------------------------------------------------------------
  // DataSourceRegistry
  // ----------------------------------------------------------------

  test("registry resolves the correct DataSource by entity type") {
    val userSrc = CountingSource(userDb)
    val postSrc = CountingSource(postDb)

    given DataSourceRegistry = DataSourceRegistry()
      .register[User](userSrc)
      .register[Post](postSrc)

    val result = interpret(FetchR.single[User](1L))
    assertEquals(result, User(1, "Alice"))
    assertEquals(userSrc.callCount, 1)
    assertEquals(postSrc.callCount, 0)   // post source untouched
  }

  test("registry lookup fails with a clear message for unregistered types") {
    given DataSourceRegistry = DataSourceRegistry()   // empty — no sources registered

    intercept[IllegalStateException]:
      interpret(FetchR.single[User](1L))
  }

  test("registering the same type twice uses the last registration") {
    val first  = CountingSource(Map(1L -> User(1, "Old")))
    val second = CountingSource(Map(1L -> User(1, "New")))

    given DataSourceRegistry = DataSourceRegistry()
      .register[User](first)
      .register[User](second)   // overrides first

    val result = interpret(FetchR.single[User](1L))
    assertEquals(result, User(1, "New"))
    assertEquals(first.callCount, 0)
    assertEquals(second.callCount, 1)
  }

  // ----------------------------------------------------------------
  // Single — no DataSource at call site
  // ----------------------------------------------------------------

  test("single[E](id) resolves DataSource from registry, not from the call site") {
    val userSrc = CountingSource(userDb)
    given DataSourceRegistry = DataSourceRegistry().register[User](userSrc)

    // Note: no datasource argument here — just the type and id
    val result = interpret(FetchR.single[User](2L).map(_.name))
    assertEquals(result, "Bob")
    assertEquals(userSrc.callCount, 1)
  }

  // ----------------------------------------------------------------
  // Applicative — independent fetches across types batched in one round
  // ----------------------------------------------------------------

  test("map2 of different types issues one batch per source in one round") {
    val userSrc = CountingSource(userDb)
    val postSrc = CountingSource(postDb)
    given DataSourceRegistry = DataSourceRegistry()
      .register[User](userSrc)
      .register[Post](postSrc)

    val fetch = FetchR.map2(
      FetchR.single[User](1L),
      FetchR.single[Post](10L),
    )((u, p) => s"${u.name} wrote '${p.title}'")

    val result = interpret(fetch)
    assertEquals(result, "Alice wrote 'FP in Scala'")
    assertEquals(userSrc.callCount, 1)
    assertEquals(postSrc.callCount, 1)
  }

  test("sequence of same type issues one batch call for all ids") {
    val userSrc = CountingSource(userDb)
    given DataSourceRegistry = DataSourceRegistry().register[User](userSrc)

    val result = interpret(FetchR.sequence(List(1L, 2L, 3L).map(FetchR.single[User])))
    assertEquals(result.map(_.name), List("Alice", "Bob", "Carol"))
    assertEquals(userSrc.callCount, 1)
    assertEquals(userSrc.lastBatchIds, Set(1L, 2L, 3L))
  }

  test("sequence of mixed types batches each type in one round") {
    val userSrc = CountingSource(userDb)
    val postSrc = CountingSource(postDb)
    given DataSourceRegistry = DataSourceRegistry()
      .register[User](userSrc)
      .register[Post](postSrc)

    val fetch = FetchR.map2(
      FetchR.sequence(List(1L, 2L).map(FetchR.single[User])),
      FetchR.sequence(List(10L, 11L).map(FetchR.single[Post])),
    )((us, ps) => (us.map(_.name), ps.map(_.title)))

    val (names, titles) = interpret(fetch)
    assertEquals(names, List("Alice", "Bob"))
    assertEquals(titles, List("FP in Scala", "Effects"))
    assertEquals(userSrc.callCount, 1)
    assertEquals(postSrc.callCount, 1)
  }

  // ----------------------------------------------------------------
  // Monad — flatMap still forces a new round
  // ----------------------------------------------------------------

  test("flatMap across types uses two rounds, each batching its type") {
    val userSrc = CountingSource(userDb)
    val postSrc = CountingSource(postDb)
    given DataSourceRegistry = DataSourceRegistry()
      .register[User](userSrc)
      .register[Post](postSrc)

    // Round 1: fetch post 10  (postSrc called once)
    // Round 2: fetch its author by authorId  (userSrc called once)
    val fetch = FetchR.single[Post](10L)
      .flatMap(post => FetchR.single[User](post.authorId))

    val result = interpret(fetch)
    assertEquals(result, User(1, "Alice"))
    assertEquals(postSrc.callCount, 1)
    assertEquals(userSrc.callCount, 1)
  }

  test("within a flatMap round, independent fetches of the same type are still batched") {
    val userSrc = CountingSource(userDb)
    val postSrc = CountingSource(postDb)
    given DataSourceRegistry = DataSourceRegistry()
      .register[User](userSrc)
      .register[Post](postSrc)

    // Round 1: fetch posts 10 and 11 together (one batch)
    // Round 2: fetch their two authors together (one batch)
    val fetch =
      FetchR.map2(FetchR.single[Post](10L), FetchR.single[Post](11L))((_, _))
        .flatMap((p1, p2) =>
          FetchR.map2(
            FetchR.single[User](p1.authorId),
            FetchR.single[User](p2.authorId),
          )((a, b) => List(a, b))
        )

    val result = interpret(fetch)
    assertEquals(result.map(_.name), List("Alice", "Bob"))
    assertEquals(postSrc.callCount, 1)
    assertEquals(userSrc.callCount, 1)
  }

  // ----------------------------------------------------------------
  // Registry is scoped — same tree, different registries
  // ----------------------------------------------------------------

  test("the same FetchR tree can be run against different registries") {
    val fetch = FetchR.single[User](1L).map(_.name)

    val prodSrc = CountingSource(Map(1L -> User(1, "Alice")))
    val testSrc = CountingSource(Map(1L -> User(1, "TestUser")))

    val prodResult =
      given DataSourceRegistry = DataSourceRegistry().register[User](prodSrc)
      interpret(fetch)

    val testResult =
      given DataSourceRegistry = DataSourceRegistry().register[User](testSrc)
      interpret(fetch)

    assertEquals(prodResult, "Alice")
    assertEquals(testResult, "TestUser")
  }
