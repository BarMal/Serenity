package com.serenity.lsp

import scala.concurrent.duration.*

import cats.effect.std.Queue
import cats.effect.unsafe.implicits.global
import cats.effect.{IO, Ref, Resource}
import com.serenity.keystroke.events.Event
import com.serenity.lsp.client.{DocumentUri, LspConnection, WorkspaceRootUri}
import com.serenity.lsp.config.LanguageId
import com.serenity.lsp.model.Diagnostic
import com.serenity.testkit.{HangBound, RopeText}
import fs2.Stream
import io.circe.Json
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A semantic tokens refresh waiting out its delay is dropped when the document changes while its server is down, so it
  * cannot start the server the restart policy is holding back.
  */
class LspManagerSemanticTokensCrashSpec extends AnyFlatSpec with Matchers with LspManagerSpecFixture:

  private val workspace = WorkspaceRootUri("file:///workspace")

  private val slowRestarts = LspSupervisionPolicy.Default.copy(initialBackoff = 4.seconds)

  "LspManager" should "not start a server for a refresh that was waiting when the document changed with its server down" in {
    val program =
      for
        effects <- Queue.unbounded[IO, Option[LspEffect]]
        servers <- Queue.unbounded[IO, MockLspServer]
        events  <- Queue.unbounded[IO, Event]
        // Set from the change made with the server down until a server starts again: only a refresh asks the provider
        // for a server, and a restart starts one without asking.
        serverDown        <- Ref[IO].of(false)
        resolvesWhileDown <- Ref[IO].of(0)
        serverProcess =
          MockLspServer
            .resource(Map("initialize" -> Json.obj("capabilities" -> Json.obj())), logger)
            .evalTap(server => serverDown.set(false) >> servers.offer(server))
            .flatMap(server =>
              LspConnection.connect(LanguageId.Scala, server.clientIn, server.clientOut, workspace, logger)
            )
        provider = new LspManager.ConnectionProvider:
          def resolve(
            languageId: LanguageId,
            fileUri: DocumentUri,
            onDiagnostics: (DocumentUri, List[Diagnostic]) => IO[Unit]
          ): IO[Option[LspManager.ResolvedConnection]] =
            serverDown.get
              .flatMap(down => IO.whenA(down)(resolvesWhileDown.update(_ + 1)))
              .as(
                Some(
                  LspManager.ResolvedConnection(LspManager.ConnectionIdentity(workspace, scalaServer), serverProcess)
                )
              )
        result <- Resource
          .make(
            LspManager
              .runWithProvider(
                Stream.fromQueueNoneTerminated(effects),
                events.offer,
                logger,
                provider,
                slowRestarts,
                semanticTokensDebounce = 1.second
              )
              .start
          )(_.cancel)
          .use { _ =>
            for
              _     <- effects.offer(Some(LspEffect.FileOpened(uri, LanguageId.Scala, RopeText("object Foo"))))
              first <- servers.take.timeout(20.seconds)
              _     <- first.drainReceived(3)
              _     <- effects.offer(Some(LspEffect.FileChanged(uri, LanguageId.Scala, RopeText("object Foo2"), 2)))
              _     <- first.takeReceived
              _     <- first.shutdown()
              _     <- IO.sleep(300.millis)
              _     <- serverDown.set(true)
              _     <- effects.offer(Some(LspEffect.FileChanged(uri, LanguageId.Scala, RopeText("object Foo3"), 3)))
              // The refresh the second change asked for was due 1 s after it.
              _        <- IO.sleep(1500.millis)
              resolves <- resolvesWhileDown.get
            yield resolves
          }
      yield result
    // Counting servers was not enough: a JVM stopped for 4.5 s (job 160259908457) let the policy's own restart land in
    // any window of real time this test waits out, and the guard itself went untested, since the restart policy also
    // refuses the refresh a server.
    HangBound.within(program, 20.seconds).unsafeRunSync() shouldBe 0
  }
