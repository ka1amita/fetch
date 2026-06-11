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
