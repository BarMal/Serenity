package com.serenity.io

import java.nio.file.Path

/** What a successful save to a local file wrote: the bytes, the digest the storage reported for them, and the words of
  * the text they were written from.
  */
final case class SavedDocument(path: Path, bytes: Array[Byte], digest: String, words: Int)
