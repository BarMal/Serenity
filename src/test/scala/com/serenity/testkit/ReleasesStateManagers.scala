package com.serenity.testkit

import scala.util.{Failure, Success, Try}

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref, Resource}
import cats.syntax.all.*
import org.scalatest.{Args, Exceptional, Failed, Outcome, Status, TestSuite, TestSuiteMixin}

/** The one way a spec takes a `Resource` it does not `use` -- above all a `StateManager`, whose effect lanes and their
  * fibers outlive the spec unless released (#3133). What a test acquires is released when that test ends, failing or
  * not; what the suite body acquires is released when the suite has run. `architectureCheck` refuses `.allocated`
  * anywhere else in the test tree, so nothing can step round this.
  *
  * The test runs on the thread ScalaTest gave it, never shifted to a pool: `TestHangBoundReporter` interrupts that
  * thread when a test overruns.
  */
trait ReleasesStateManagers extends TestSuiteMixin:
  this: TestSuite =>

  private val inTest        = Ref.unsafe[IO, Boolean](false)
  private val testReleases  = Ref.unsafe[IO, List[IO[Unit]]](Nil)
  private val suiteReleases = Ref.unsafe[IO, List[IO[Unit]]](Nil)

  /** Acquires `resource` for the running test, or for the whole suite when called from the suite body. */
  protected def acquire[A](resource: Resource[IO, A]): IO[A] =
    IO.uncancelable { _ =>
      resource.allocated.flatMap { (value, release) =>
        inTest.get.flatMap(during => (if during then testReleases else suiteReleases).update(release :: _)).as(value)
      }
    }

  protected def own[A](resource: Resource[IO, A]): A = acquire(resource).unsafeRunSync()

  abstract override def withFixture(test: NoArgTest): Outcome =
    inTest.set(true).unsafeRunSync()
    val outcome = Try(super.withFixture(test))
    inTest.set(false).unsafeRunSync()
    val releaseFailure = releaseAll(testReleases).unsafeRunSync()
    (outcome, releaseFailure) match
      case (Success(ran), Some(error)) if ran.isSucceeded => Failed(error)
      case (Success(ran), _)                              => ran
      case (Failure(error), _)                            => Exceptional(error)

  abstract override def run(testName: Option[String], args: Args): Status =
    val status = super.run(testName, args)
    status.whenCompleted(_ => releaseAll(suiteReleases).void.unsafeRunSync())
    status

  /** Releases newest first, every one even when an earlier one fails, and answers the first failure. */
  private def releaseAll(releases: Ref[IO, List[IO[Unit]]]): IO[Option[Throwable]] =
    releases.getAndSet(Nil).flatMap(_.traverse(_.attempt)).map(_.collectFirst { case Left(error) => error })
