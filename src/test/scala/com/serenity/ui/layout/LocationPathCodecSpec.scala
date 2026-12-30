package com.serenity.ui.layout

import java.nio.file.Path

import _root_.io.circe.parser.decode
import _root_.io.circe.syntax.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** #3225 S4c: a location may name its document. Sessions saved before it could still decode, as the same document. */
class LocationPathCodecSpec extends AnyFlatSpec with Matchers:

  "A saved outline symbol" should "decode without a path, from a session saved before locations named documents" in {
    val legacy = """{"Outline":{"symbols":[{"name":"One","kind":"Heading","location":{"line":2,"column":0}}]}}"""

    decode[SessionPanelContent](legacy) shouldBe Right(
      SessionPanelContent.Outline(List(Symbol("One", SymbolKind.Heading, Location(2, 0))))
    )
  }

  it should "keep the document a location names" in {
    val saved = SessionPanelContent.Outline(
      List(Symbol("Night", SymbolKind.Heading, Location(4, 0, Some(Path.of("/books/night/02.md")))))
    )

    decode[SessionPanelContent](saved.asJson.noSpaces) shouldBe Right(saved)
  }
