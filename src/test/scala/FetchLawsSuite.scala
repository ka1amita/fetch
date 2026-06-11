package com.matejkala.readbehind

import cats.Eq
import cats.laws.discipline.MonadTests
import munit.DisciplineSuite
import org.scalacheck.Arbitrary

class FetchLawsSuite extends DisciplineSuite:

  given [A: Arbitrary]: Arbitrary[Fetch[A]] = Arbitrary(
    Arbitrary.arbitrary[A].map(Fetch.pure)
  )

  given [A: Eq]: Eq[Fetch[A]] = Eq.by(Fetch.run)

  checkAll("Fetch.MonadLaws", MonadTests[Fetch].monad[Int, String, Long])