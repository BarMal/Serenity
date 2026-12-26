/** A thread for AWT to name the application after, which is why its class is lower case and in no package. X11's
  * toolkit calls every window by the class whose method began the thread that loads it, and has no setting for it.
  */
final class serenity(task: Runnable) extends Thread("serenity"):
  override def run(): Unit = task.run()
