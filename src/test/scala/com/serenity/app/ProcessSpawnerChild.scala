package com.serenity.app

import java.util.concurrent.CountDownLatch

/** Run by [[ProcessSpawnerSpec]] as a JVM of its own, the kind of process the spawner starts, so the spec holds on
  * every OS (a shell would not: on a Windows runner the first `bash` on the path is WSL's launcher). `print-two-lines`
  * prints two lines and exits; `never-finish` waits on a latch nothing releases, so only the spawner's timeout ends it.
  */
object ProcessSpawnerChild:

  def main(args: Array[String]): Unit =
    args.toList match
      case List("print-two-lines") =>
        System.out.println("one")
        System.out.println("two")
      case List("never-finish") => CountDownLatch(1).await()
      case other =>
        System.err.println(s"unknown mode: ${other.mkString(" ")}")
        System.exit(2)
