import org.objectweb.asm.{ClassReader, ClassVisitor, ClassWriter, MethodVisitor, Opcodes}

/** Keeps Cats Effect from starting the JVM's management server while the packaged app launches (#2422).
  *
  * Cats Effect publishes metrics of its thread pool and its CPU starvation check as management beans, on the way to
  * `IOApp.run`. The first bean starts the platform server, which reads the JDK's whole command and Flight Recorder
  * catalogue: about 50 ms of the first frame, for metrics Serenity never reads. `cats.effect.tracing.mode=none` stops
  * only the thread pool's beans, and costs the fiber traces in crash reports.
  *
  * Only Cats Effect's own beans go. The server still starts for whoever asks for it, such as a profiler that attaches.
  */
object QuietCatsEffect {

  val Module: String = "org.typelevel:cats-effect_3"

  /** What the third-party notices and the SBOM say of the module beyond its rewritten lambdas. */
  val Notice: String =
    "its metrics are not registered as management beans; see project/QuietCatsEffect.scala"

  private val ThreadPool = "cats/effect/unsafe/IORuntimeCompanionPlatform"
  private val Starvation = "cats/effect/metrics/JvmCpuStarvationMetrics$"

  private val StarvationMetrics =
    "(Lcats/effect/unsafe/metrics/CpuStarvationSampler;)Lcats/effect/kernel/Resource;"

  /** The changes a class needs before it registers no bean. A Cats Effect whose classes need another number stops the
    * build, so that an upgrade cannot quietly bring the server back.
    */
  private val Expected = Map(ThreadPool -> 2, Starvation -> 1)

  val patch: ArchivableLambdas.Patch =
    ArchivableLambdas.Patch(Expected.keySet.map(_ + ".class"), bytes => quiet(bytes))

  private def quiet(bytes: Array[Byte]): Array[Byte] = {
    val reader  = new ClassReader(bytes)
    val owner   = reader.getClassName
    val writer  = new ClassWriter(reader, 0)
    var changes = 0
    reader.accept(
      new ClassVisitor(Opcodes.ASM9, writer) {
        override def visitMethod(
          access: Int,
          name: String,
          descriptor: String,
          signature: String,
          exceptions: Array[String]
        ): MethodVisitor = {
          val method = super.visitMethod(access, name, descriptor, signature, exceptions)
          if (owner == Starvation && name == "apply" && descriptor == StarvationMetrics) {
            changes += 1
            emptyResource(method)
            null
          } else
            new MethodVisitor(Opcodes.ASM9, method) {
              // The thread pool registers nothing when there is no server, which it is told by a null.
              override def visitMethodInsn(op: Int, of: String, called: String, d: String, interface: Boolean): Unit =
                if (owner == ThreadPool && called == "getPlatformMBeanServer") {
                  changes += 1
                  super.visitInsn(Opcodes.ACONST_NULL)
                } else super.visitMethodInsn(op, of, called, d, interface)
            }
        }
      },
      0
    )
    if (changes != Expected(owner))
      sys.error(s"QuietCatsEffect: $owner needed $changes changes, not ${Expected(owner)}; Cats Effect has changed")
    writer.toByteArray
  }

  private def emptyResource(method: MethodVisitor): Unit = {
    val resource = "cats/effect/kernel/Resource$"
    method.visitCode()
    method.visitFieldInsn(Opcodes.GETSTATIC, resource, "MODULE$", s"L$resource;")
    method.visitMethodInsn(Opcodes.INVOKEVIRTUAL, resource, "unit", "()Lcats/effect/kernel/Resource;", false)
    method.visitInsn(Opcodes.ARETURN)
    method.visitMaxs(1, 2)
    method.visitEnd()
  }

}
