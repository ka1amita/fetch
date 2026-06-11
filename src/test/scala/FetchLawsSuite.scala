package com.matejkala.readbehind

import cats.Eq
import cats.laws.discipline.MonadTests
import munit.DisciplineSuite
import org.scalacheck.{Arbitrary, Gen}

class FetchLawsSuite extends DisciplineSuite:

  private def keyGen: Gen[Int] = Gen.chooseNum(1, 10)

  private def mapGen[A: Arbitrary]: Gen[Map[Int, A]] = Gen.mapOf(Gen.zip(keyGen, Arbitrary.arbitrary[A]))

  given [A: Arbitrary]: Arbitrary[Fetch[A]] = Arbitrary(
    Gen.frequency(
      1 -> Arbitrary.arbitrary[A].map(Fetch.pure),
      1 -> (for
        key <- keyGen
        base <- mapGen
        a <- Arbitrary.arbitrary[A]
        present <- Gen.oneOf(true, false)
        data = if present then base + (key -> a) else base - key
      yield Fetch.request(key, SourceMock(data))),
      1 -> (for
        key <- keyGen
        base1 <- mapGen
        base2 <- mapGen[A]
        a <- Arbitrary.arbitrary[A]
        present <- Gen.oneOf(true, false)
        data1 = if present then base1 + (key -> a) else base1 - key
      yield Fetch.request(OneOf2.First(key), Source2Mock(data1, base2))),
      1 -> (for
        key <- keyGen
        base1 <- mapGen[A]
        base2 <- mapGen
        a <- Arbitrary.arbitrary[A]
        present <- Gen.oneOf(true, false)
        data2 = if present then base2 + (key -> a) else base2 - key
      yield Fetch.request(OneOf2.Second(key), Source2Mock(base1, data2)))
    )
  )

  given [A: Eq]: Eq[Fetch[A]] = Eq.by(Fetch.run)

  checkAll("Fetch.MonadLaws", MonadTests[Fetch].monad[Int, String, Long])
