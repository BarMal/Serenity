package com.serenity.lsp

import scala.concurrent.duration.*

import cats.effect.IO
import cats.syntax.all.*
import com.serenity.lsp.model.SemanticTokensFeatures
import com.serenity.testkit.VirtualTime.runVirtual
import io.circe.Json
import org.scalatest.flatspec.AnyFlatSpec

/** A server that never answers `textDocument/semanticTokens/full` -- Metals while it waits for the user to import the
  * build (#2570 item 10) -- on a virtual clock: asking again at once for every edit costs it, and the user, the same
  * ten-second timeout every time.
  */
class LspManagerSemanticTokensBackoffSpec extends AnyFlatSpec with SemanticTokensFakeServer:

  private val fullMethod = "textDocument/semanticTokens/full"

  private def drainOutgoing(server: FakeServer): IO[List[Json]] =
    server.connection.tryTakeOutgoing.flatMap {
      case Some(Some(message)) => drainOutgoing(server).map(message :: _)
      case Some(None) | None   => IO.pure(Nil)
    }

  private def fullRequestsIn(server: FakeServer, messages: List[Json]): Int =
    messages.count(message => server.methodOf(message) == fullMethod)

  "LspManager" should "send fewer whole-document requests than it was asked for while the server keeps timing out" in
    runVirtual(
      fakeServer.use { server =>
        val edits = 8
        for
          _       <- server.announce(SemanticTokensFeatures.FullOnly)
          _       <- server.open()
          opening <- server.nextRequest
          _ = opening.method shouldBe fullMethod
          sent <- (1 to edits).toList.traverse { version =>
            server.edit(s"object Foo$version", version + 1) >>
              IO.sleep(60.seconds) >>
              drainOutgoing(server).map(fullRequestsIn(server, _))
          }
          _ <- server.stop
        yield
          // Each edit is a request the server will time out on again; a client that backs off asks for fewer.
          (1 + sent.sum) should be < (1 + edits)
      }
    )
