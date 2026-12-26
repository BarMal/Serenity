import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global

/** Run by `WindowClassSpec` in a separate JVM: launches the app as a user does, and prints the name AWT gave it. The
  * toolkit starts its event thread once it has settled on the name, and asking AWT anything sooner would load it here
  * instead of where the app does.
  */
object WindowClassChild:

  def main(args: Array[String]): Unit =
    (toolkitStarted >> IO(println(s"window class: $windowClass"))).unsafeRunAndForget()
    Main.main(args)

  private def toolkitStarted: IO[Unit] =
    IO(Thread.getAllStackTraces.keySet.asScala.exists(_.getName == "AWT-XAWT"))
      .flatMap(started => if started then IO.unit else IO.sleep(20.millis) >> toolkitStarted)

  private def windowClass: String =
    val name = Class.forName("sun.awt.X11.XToolkit").getDeclaredField("awtAppClassName")
    name.setAccessible(true)
    String.valueOf(name.get(null))
