package com.serenity.input

import java.nio.file.Paths

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** RFC 2483 `text/uri-list` as the files a drop names, whichever window system carried it. */
class UriListSpec extends AnyFlatSpec with Matchers:

  private val directory = Paths.get(System.getProperty("java.io.tmpdir"))
  private val notes     = directory.resolve("notes.md")
  private val spaced    = directory.resolve("a b.txt")

  "UriList.paths" should "read each file URI, decoding what the URI escapes" in {
    UriList.paths(s"${notes.toUri}\r\n${spaced.toUri}\r\n") shouldBe List(notes, spaced)
  }

  it should "skip comment lines, blank lines and URIs that are not files" in {
    UriList.paths(s"# dragged from a file manager\n\nhttps://example.com/notes.md\n${notes.toUri}\n") shouldBe
      List(notes)
  }

  it should "skip a line that is not a URI at all" in {
    UriList.paths(s"not a uri\n${notes.toUri}\n") shouldBe List(notes)
  }

  it should "give nothing for an empty list" in {
    UriList.paths("") shouldBe Nil
  }
