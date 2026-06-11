package com.matejkala.readbehind

import cats.Eq
import cats.laws.discipline.MonadTests
import munit.DisciplineSuite
import org.scalacheck.{Arbitrary, Gen}

class FetchLawsSuite extends DisciplineSuite:

  private class SourceStub[ID, R](data: Map[ID, R]) extends Source[ID, R]:

    def fetchBatch(ids: Set[ID]): Map[ID, R] = data.filter((id, _) => ids.contains(id))

  given [A: Arbitrary]: Arbitrary[Fetch[A]] = Arbitrary(
    Gen.frequency(
      1 -> Arbitrary.arbitrary[A].map(Fetch.pure),
      1 -> (for
        key <- Gen.chooseNum(1, 10)
        base <- Gen.mapOf(Gen.zip(Gen.chooseNum(1, 10), Arbitrary.arbitrary[A]))
        a <- Arbitrary.arbitrary[A]
        present <- Gen.oneOf(true, false)
        data = if present then base + (key -> a) else base - key
      yield Fetch.request(key, SourceStub(data)))
    )
  )

  given [A: Eq]: Eq[Fetch[A]] = Eq.by(Fetch.run)

  checkAll("Fetch.MonadLaws", MonadTests[Fetch].monad[Int, String, Long])
