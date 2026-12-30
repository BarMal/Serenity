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
/** Something that takes a `Resource` and releases it later, at a moment it decides: a test's end, a suite's end, or the
  * end of a [[StateManagerOwner.scoped]] block. Builders that a spec and a benchmark both use take one, so each caller
  * decides how long what they build lives.
  */
trait StateManagerOwner:
  def own[A](resource: Resource[IO, A]): A

object StateManagerOwner:

  /** Runs `body` with an owner that releases everything `body` owned, newest first, once `body` returns or fails. */
  def scoped[A](body: StateManagerOwner ?=> A): A =
    val releases = Ref.unsafe[IO, List[IO[Unit]]](Nil)
    val owner = new StateManagerOwner:
      def own[B](resource: Resource[IO, B]): B = allocateInto(releases)(resource).unsafeRunSync()
    val outcome        = Try(body(using owner))
    val releaseFailure = releaseAll(releases).unsafeRunSync()
    IO.fromTry(outcome.flatMap(value => releaseFailure.fold(Success(value))(Failure(_)))).unsafeRunSync()

  /** An owner whose resources live until [[Opened.release]], for a caller whose lifetimes do not nest in a block: a
    * benchmark releases each call's fixture between calls.
    */
  final class Opened private[StateManagerOwner] () extends StateManagerOwner:
    private val releases = Ref.unsafe[IO, List[IO[Unit]]](Nil)

    def own[A](resource: Resource[IO, A]): A = allocateInto(releases)(resource).unsafeRunSync()

    /** Releases everything owned so far, newest first, every one even when an earlier one fails, then fails with the
      * first failure.
      */
    def release(): Unit =
      releaseAll(releases).flatMap(_.fold(IO.unit)(IO.raiseError)).unsafeRunSync()

  def opened(): Opened = new Opened()

  private[testkit] def allocateInto[A](releases: Ref[IO, List[IO[Unit]]])(resource: Resource[IO, A]): IO[A] =
    IO.uncancelable(_ => resource.allocated.flatMap((value, release) => releases.update(release :: _).as(value)))

  /** Releases newest first, every one even when an earlier one fails, and answers the first failure. */
  private[testkit] def releaseAll(releases: Ref[IO, List[IO[Unit]]]): IO[Option[Throwable]] =
    releases.getAndSet(Nil).flatMap(_.traverse(_.attempt)).map(_.collectFirst { case Left(error) => error })

trait ReleasesStateManagers extends TestSuiteMixin:
  this: TestSuite =>
  import StateManagerOwner.{allocateInto, releaseAll}

  private val inTest        = Ref.unsafe[IO, Boolean](false)
  private val testReleases  = Ref.unsafe[IO, List[IO[Unit]]](Nil)
  private val suiteReleases = Ref.unsafe[IO, List[IO[Unit]]](Nil)
  private val virtualScope  = IOLocal[Option[Ref[IO, List[IO[Unit]]]]](None).unsafeRunSync()

  /** Acquires `resource` for the running test, or for the whole suite when called from the suite body. */
  protected def acquire[A](resource: Resource[IO, A]): IO[A] =
    virtualScope.get
      .flatMap(_.fold(inTest.get.map(during => if during then testReleases else suiteReleases))(IO.pure))
      .flatMap(allocateInto(_)(resource))

  /** The same scoping as [[own]], for builders that take an owner. */
  protected given StateManagerOwner with
    def own[A](resource: Resource[IO, A]): A = ReleasesStateManagers.this.own(resource)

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
