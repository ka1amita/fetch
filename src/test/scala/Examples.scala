package com.matejkala.readbehind

import cats.syntax.all.*

class Examples extends munit.FunSuite:

  test("Example with Option-valued fetches uses and mapping function") {
    val users = Map(
      1L -> User(1, "Alice"),
    )

    val userSrc = SourceMock(users.view.mapValues(_.some).toMap + (-1L -> none[User]))

    def describe(id: Long, maybeUser: Option[User]): String =
      maybeUser.fold(s"user with $id ID is not found")(u => s"user with $id ID is ${u.name}")

    val fetch =
      (Fetch.request[Long, Option[User]](1L, userSrc) product Fetch.request[Long, Option[User]](-1L, userSrc))
        .flatMap(_ =>
          Fetch.map2(
            Fetch.request[Long, Option[User]](1L, userSrc),
            Fetch.request[Long, Option[User]](-1L, userSrc),
          )((u1, u2) => s"${describe(1L, u1)} / ${describe(-1L, u2)}")
        )

    val result = Fetch.run(fetch)

    assertEquals(result, "user with 1 ID is Alice / user with -1 ID is not found".some)
  }

  test("Source2 example: Spring-style repository with findAllByIdOrName, batching, and cross-key caching") {
    var calls = 0
    val users = Set(User(1, "Alice"), User(2, "Bob"), User(3, "Carol"))

    def findAllByIdOrName(ids: Iterable[Long], names: Iterable[String]): Iterable[User] =
      calls += 1
      users.filter(u => ids.toSet.contains(u.id) || names.toSet.contains(u.name)).toSeq

    val userByIdOrNameSrc: IndexedSource[OneOf2[Long, String], User] =
      IndexedSource.of2(findAllByIdOrName)(u => u.id.some, u => u.name.some)

    val fetch =
      Fetch.map2(
          Fetch.request(OneOf2.First(1L), userByIdOrNameSrc),
          Fetch.request(OneOf2.First(2L), userByIdOrNameSrc)
        )(List(_, _))
        .flatMap(users => Fetch.sequence(users.map(u => Fetch.request(OneOf2.Second(u.name), userByIdOrNameSrc))))

    assertEquals(Fetch.run(fetch), List(User(1, "Alice"), User(2, "Bob")).some)
    assertEquals(calls, 1)
  }
