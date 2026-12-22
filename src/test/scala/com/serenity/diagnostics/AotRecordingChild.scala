package com.serenity.diagnostics

/** A launch that ends the way the editor does, through [[NativeExit]], small enough to run from a jar of its own: the
  * JVM writes an AOT configuration only for classes it loaded from jars.
  */
object AotRecordingChild:

  def main(args: Array[String]): Unit =
    val loaded = List("recorded", "classes").mkString(" ")
    NativeExit.now(if loaded.isEmpty then 1 else 0)
