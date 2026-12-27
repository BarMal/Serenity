package com.serenity.testkit

import scala.util.{Failure, Success, Try}

import cats.effect.unsafe.implicits.global
import cats.effect.{IO, IOLocal, Ref, Resource}
import cats.syntax.all.*
import org.scalatest.{Args, Exceptional, Failed, Outcome, Status, TestSuite, TestSuiteMixin}

/** The one way a spec takes a `Resource` it does not `use` -- above all a `StateManager`, whose effect lanes and their
  * fibers outlive the spec unless released (#3133). What a test acquires is released when that test ends, failing or
  * not; what the suite body acquires is released when the suite has run. `architectureCheck` refuses `.allocated`
  * anywhere else in the test tree, so nothing can step round this.
  *
  * The test runs on the thread ScalaTest gave it, never shifted to a pool: `TestHangBoundReporter` interrupts that
  * thread when a test overruns.
  *
  * A program under virtual time runs through [[runVirtualOwning]]: what it acquires lives on the virtual runtime, whose
  * fibers stop being scheduled once the program ends, so it must be released inside the program, not after the test.
  */
trait ReleasesStateManagers extends TestSuiteMixin:
  this: TestSuite =>

  private val inTest        = Ref.unsafe[IO, Boolean](false)
  private val testReleases  = Ref.unsafe[IO, List[IO[Unit]]](Nil)
  private val suiteReleases = Ref.unsafe[IO, List[IO[Unit]]](Nil)
  private val virtualScope  = IOLocal[Option[Ref[IO, List[IO[Unit]]]]](None).unsafeRunSync()

  /** Acquires `resource` for the running test, or for the whole suite when called from the suite body. */
  protected def acquire[A](resource: Resource[IO, A]): IO[A] =
    IO.uncancelable { _ =>
      resource.allocated.flatMap { (value, release) =>
        virtualScope.get
          .flatMap(_.fold(inTest.get.map(during => if during then testReleases else suiteReleases))(IO.pure))
          .flatMap(_.update(release :: _))
          .as(value)
      }
    }

  /** Runs `program` under virtual time, releasing what it acquired before the program ends. */
  protected def runVirtualOwning[A](program: IO[A]): A =
    VirtualTime.runVirtual(
      Ref.of[IO, List[IO[Unit]]](Nil).flatMap { scope =>
        virtualScope.set(Some(scope)) >>
          program.guarantee(releaseAll(scope).flatMap(_.fold(IO.unit)(IO.raiseError)))
      }
    )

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
