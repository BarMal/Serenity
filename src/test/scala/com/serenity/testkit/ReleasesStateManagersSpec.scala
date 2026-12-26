package com.serenity.testkit

import scala.concurrent.duration.*

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref, Resource}
import org.scalatest.events.{Event, TestFailed, TestSucceeded}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.{Args, Reporter}

class ReleasesStateManagersSpec extends AnyFlatSpec with Matchers:
  import ReleasesStateManagersSpec.*

  private def runQuietly(suite: AnyFlatSpec): Vector[Event] =
    val events             = Ref.unsafe[IO, Vector[Event]](Vector.empty)
    val reporter: Reporter = event => events.update(_ :+ event).unsafeRunSync()
    suite.run(None, Args(reporter)).waitUntilCompleted()
    events.get.unsafeRunSync()

  "A test that fails" should "still release what it acquired" in {
    val released = Ref.unsafe[IO, Vector[String]](Vector.empty)
    val events   = runQuietly(new FailingTest(released))
    events.collect { case failed: TestFailed => failed.testName } shouldBe Vector("it should fail after acquiring")
    released.get.unsafeRunSync() shouldBe Vector("test")
  }

  "A test" should "release what it acquired before the next test starts" in {
    val released = Ref.unsafe[IO, Vector[String]](Vector.empty)
    val events   = runQuietly(new TwoTests(released))
    events.count(_.isInstanceOf[TestSucceeded]) shouldBe 2
    released.get.unsafeRunSync() shouldBe Vector("first", "seen by second: first", "second")
  }

  "The suite body" should "have what it acquired released once every test has run" in {
    val released = Ref.unsafe[IO, Vector[String]](Vector.empty)
    runQuietly(new SuiteScoped(released))
    released.get.unsafeRunSync() shouldBe Vector("test", "suite")
  }

  "A resource acquired under virtual time" should "be released inside the virtual program" in {
    val released = Ref.unsafe[IO, Vector[String]](Vector.empty)
    val events   = runQuietly(new VirtualTest(released))
    events.count(_.isInstanceOf[TestSucceeded]) shouldBe 1
    released.get.unsafeRunSync() shouldBe Vector("virtual release ran on virtual time")
  }

  "A release that fails" should "fail a test that otherwise passed" in {
    val events = runQuietly(new FailingRelease)
    events.collect { case failed: TestFailed => failed.testName } shouldBe Vector(
      "it should pass but leave a failing release"
    )
  }

  "StateManagerOwner.scoped" should "release what its body owned once the body returns" in {
    val released = Ref.unsafe[IO, Vector[String]](Vector.empty)
    val answer = StateManagerOwner.scoped {
      summon[StateManagerOwner].own(recorded(released, "first"))
      summon[StateManagerOwner].own(recorded(released, "second"))
      released.get.unsafeRunSync().size
    }
    answer shouldBe 0
    released.get.unsafeRunSync() shouldBe Vector("second", "first")
  }

  it should "release what its body owned when the body fails, and pass the failure on" in {
    val released = Ref.unsafe[IO, Vector[String]](Vector.empty)
    val failure = intercept[IllegalStateException](StateManagerOwner.scoped {
      summon[StateManagerOwner].own(recorded(released, "owned"))
      IO.raiseError[Unit](new IllegalStateException("body failed")).unsafeRunSync()
    })
    failure.getMessage shouldBe "body failed"
    released.get.unsafeRunSync() shouldBe Vector("owned")
  }

  "A suite's given owner" should "release per test, as own does" in {
    val released = Ref.unsafe[IO, Vector[String]](Vector.empty)
    runQuietly(new OwnerGivenPerTest(released))
    released.get.unsafeRunSync() shouldBe Vector("first", "seen by second: first", "second")
  }

object ReleasesStateManagersSpec:

  private def ownedThrough(released: Ref[IO, Vector[String]], label: String)(using owner: StateManagerOwner): Unit =
    owner.own(recorded(released, label))

  final private class OwnerGivenPerTest(released: Ref[IO, Vector[String]])
      extends AnyFlatSpec
      with ReleasesStateManagers:
    "the first" should "own through the given" in ownedThrough(released, "first")
    "the second" should "see the first already released" in {
      val seen = released.get.unsafeRunSync().mkString(", ")
      released.update(_ :+ s"seen by second: $seen").unsafeRunSync()
      ownedThrough(released, "second")
    }

  private def recorded(released: Ref[IO, Vector[String]], label: String): Resource[IO, Unit] =
    Resource.make(IO.unit)(_ => released.update(_ :+ label))

  final private class FailingTest(released: Ref[IO, Vector[String]]) extends AnyFlatSpec with ReleasesStateManagers:
    "it" should "fail after acquiring" in {
      own(recorded(released, "test"))
      fail("on purpose")
    }

  final private class TwoTests(released: Ref[IO, Vector[String]]) extends AnyFlatSpec with ReleasesStateManagers:
    "the first" should "acquire" in own(recorded(released, "first"))
    "the second" should "see the first already released" in {
      val seen = released.get.unsafeRunSync().mkString(", ")
      released.update(_ :+ s"seen by second: $seen").unsafeRunSync()
      own(recorded(released, "second"))
    }

  final private class SuiteScoped(released: Ref[IO, Vector[String]]) extends AnyFlatSpec with ReleasesStateManagers:
    own(recorded(released, "suite"))
    "it" should "run with the suite's resource held" in own(recorded(released, "test"))

  /** The release sleeps, as a lane drain does: only the virtual clock can wake it, so a release run after the program
    * -- on a runtime nothing schedules any more -- would never finish.
    */
  final private class VirtualTest(released: Ref[IO, Vector[String]]) extends AnyFlatSpec with ReleasesStateManagers:
    "it" should "release before the virtual program ends" in runVirtualOwning(
      acquire(
        Resource.make(IO.unit)(_ => IO.sleep(1.hour) >> released.update(_ :+ "virtual release ran on virtual time"))
      )
    )

  final private class FailingRelease extends AnyFlatSpec with ReleasesStateManagers:
    "it" should "pass but leave a failing release" in
      own(Resource.make(IO.unit)(_ => IO.raiseError(new IllegalStateException("release failed"))))
