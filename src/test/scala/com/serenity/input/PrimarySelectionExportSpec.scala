package com.serenity.input

import scala.concurrent.duration.*

import cats.effect.{IO, Ref}
import com.serenity.testkit.VirtualTime.runVirtual
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger

/** The primary selection is written once a selection settles (#3143), so a drag or a run of Shift+arrows starts one
  * clipboard tool, not one per step.
  */
class PrimarySelectionExportSpec extends AnyFlatSpec with Matchers:

  given Logger[IO] = NoOpLogger[IO]

  private def exported(steps: PrimarySelectionExport => IO[Unit], failing: Boolean = false): Vector[String] =
    runVirtual(
      Ref.of[IO, Vector[String]](Vector.empty).flatMap { written =>
        val write: String => IO[Either[ClipboardFailure, Unit]] =
          text => written.update(_ :+ text).as(if failing then Left(ClipboardFailure.NoTool) else Right(()))
        PrimarySelectionExport.resource(write).use(steps) >> written.get
      }
    )

  "PrimarySelectionExport" should "write a selection once it has stayed the same for 150 ms" in {
    exported(exporter => exporter.offer("chosen") >> IO.sleep(160.millis)) shouldBe Vector("chosen")
  }

  it should "not write a selection that changes again sooner" in {
    exported(exporter => exporter.offer("chosen") >> IO.sleep(149.millis)) shouldBe Vector.empty
  }

  it should "write a burst of changes once, as its last selection" in {
    exported(exporter =>
      exporter.offer("c") >> IO.sleep(40.millis) >> exporter.offer("ch") >> IO.sleep(40.millis) >>
        exporter.offer("cho") >> IO.sleep(160.millis)
    ) shouldBe Vector("cho")
  }

  it should "write each selection that settles" in {
    exported(exporter =>
      exporter.offer("first") >> IO.sleep(200.millis) >> exporter.offer("second") >> IO.sleep(200.millis)
    ) shouldBe Vector("first", "second")
  }

  it should "not write the same selection twice in a row" in {
    exported(exporter =>
      exporter.offer("same") >> IO.sleep(200.millis) >> exporter.offer("same") >> IO.sleep(200.millis)
    ) shouldBe Vector("same")
  }

  it should "keep writing after a write fails, without raising" in {
    exported(
      exporter => exporter.offer("first") >> IO.sleep(200.millis) >> exporter.offer("second") >> IO.sleep(200.millis),
      failing = true
    ) shouldBe Vector("first", "second")
  }
