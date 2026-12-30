import java.io.File
import java.util.jar.JarFile

import scala.collection.JavaConverters._
import scala.util.Try

import org.objectweb.asm.{ClassReader, ClassVisitor, ClassWriter, Handle, MethodVisitor, Opcodes}

/** Keeps lazy vals compiled by Scala 3.0 to 3.7 off `sun.misc.Unsafe`, so the packaged app launches on JDK 24 and later
  * without its warning (#3225).
  *
  * Those lazy vals -- most libraries in the jar, MPL-licensed pureconfig among them -- only ever reach Unsafe through
  * `scala.runtime.LazyVals$`, by passing it back the field offset it gave them. So no caller is touched: the five calls
  * `LazyVals$` makes on Unsafe become calls to `com.serenity.runtime.LazyValHandles`, which hands out ids instead of
  * offsets and reads and swaps through a `VarHandle`. Each call keeps its arguments, the Unsafe instance first, and the
  * shim's static method takes that instance too, so nothing about the stack changes.
  *
  * A scala-library whose `LazyVals$` makes any other call on Unsafe, or these calls a different number of times, stops
  * the build, and so does a class anywhere on the classpath that uses a member of `LazyVals$` not known here. Once
  * every library is built by a Scala whose lazy vals do not use Unsafe, this file, LazyValHandles and the jar check go
  * in one commit.
  */
object LazyValsWithoutUnsafe {

  val Module: String = "org.scala-lang:scala-library"

  /** What the third-party notices and the SBOM say of the module beyond its rewritten lambdas. */
  val Notice: String =
    "scala.runtime.LazyVals$ reads and swaps lazy-val fields through VarHandles instead of sun.misc.Unsafe; see " +
      "project/LazyValsWithoutUnsafe.scala"

  private val LazyVals = "scala/runtime/LazyVals$"
  private val Unsafe   = "sun/misc/Unsafe"
  private val Shim     = "com/serenity/runtime/LazyValHandles"

  /** Each Unsafe call `LazyVals$` makes, by name and descriptor, and how many times it makes it. */
  private val Expected: Map[(String, String), Int] = Map(
    ("objectFieldOffset", "(Ljava/lang/reflect/Field;)J")                                  -> 2,
    ("staticFieldOffset", "(Ljava/lang/reflect/Field;)J")                                  -> 1,
    ("compareAndSwapLong", "(Ljava/lang/Object;JJJ)Z")                                     -> 1,
    ("compareAndSwapObject", "(Ljava/lang/Object;JLjava/lang/Object;Ljava/lang/Object;)Z") -> 1,
    ("getLongVolatile", "(Ljava/lang/Object;J)J")                                          -> 1
  )

  /** The public members of `LazyVals$` another class may use: those of scala-library 3.9, none of which reaches Unsafe
    * but through the calls above.
    */
  val KnownMembers: Set[String] = Set(
    "MODULE$",
    "Evaluating",
    "NullValue",
    "Names",
    "BITS_PER_LAZY_VAL",
    "STATE",
    "CAS",
    "objCAS",
    "setFlag",
    "wait4Notification",
    "get",
    "getOffset",
    "getStaticFieldOffset",
    "getOffsetStatic"
  )

  val patch: ArchivableLambdas.Patch = ArchivableLambdas.Patch(Set(s"$LazyVals.class"), withoutUnsafe)

  /** `LazyVals$` with its calls on Unsafe made on the shim; the static field holding the instance is kept. */
  def withoutUnsafe(bytes: Array[Byte]): Array[Byte] = {
    val reader = new ClassReader(bytes)
    val writer = new ClassWriter(reader, 0)
    val made   = scala.collection.mutable.Map.empty[(String, String), Int].withDefaultValue(0)
    reader.accept(
      new ClassVisitor(Opcodes.ASM9, writer) {
        override def visitMethod(
          access: Int,
          name: String,
          descriptor: String,
          signature: String,
          exceptions: Array[String]
        ): MethodVisitor =
          new MethodVisitor(Opcodes.ASM9, super.visitMethod(access, name, descriptor, signature, exceptions)) {
            override def visitMethodInsn(op: Int, owner: String, called: String, d: String, interface: Boolean): Unit =
              if (owner == Unsafe && op == Opcodes.INVOKEVIRTUAL) {
                made((called, d)) += 1
                super.visitMethodInsn(Opcodes.INVOKESTATIC, Shim, called, s"(Ljava/lang/Object;${d.drop(1)}", false)
              } else super.visitMethodInsn(op, owner, called, d, interface)
          }
      },
      0
    )
    if (made.toMap != Expected)
      sys.error(
        s"LazyValsWithoutUnsafe: $LazyVals calls Unsafe as ${made.toMap.toList.sorted.mkString(", ")}, not as " +
          s"${Expected.toList.sorted.mkString(", ")}; scala-library has changed"
      )
    writer.toByteArray
  }

  /** The members of `LazyVals$` that `bytes`, a class other than `LazyVals$` itself, uses and [[KnownMembers]] does not
    * list.
    */
  def unknownMembersUsed(bytes: Array[Byte]): Set[String] =
    Try(new ClassReader(bytes)).toOption.filterNot(_.getClassName == LazyVals).fold(Set.empty[String]) { reader =>
      val used = scala.collection.mutable.Set.empty[String]
      reader.accept(
        new ClassVisitor(Opcodes.ASM9) {
          override def visitMethod(
            access: Int,
            name: String,
            descriptor: String,
            signature: String,
            exceptions: Array[String]
          ): MethodVisitor =
            new MethodVisitor(Opcodes.ASM9) {
              override def visitMethodInsn(op: Int, owner: String, called: String, d: String, i: Boolean): Unit =
                if (owner == LazyVals) used += called
              override def visitFieldInsn(op: Int, owner: String, field: String, d: String): Unit =
                if (owner == LazyVals) used += field
            }
        },
        ClassReader.SKIP_FRAMES
      )
      used.toSet -- KnownMembers
    }

  /** Each class of `classpath` that uses a member of `LazyVals$` not listed here, with the members, or nothing. */
  def unknownUses(classpath: Seq[File]): Seq[(String, Set[String])] =
    classpath.flatMap { file =>
      if (file.getName.endsWith(".jar")) {
        val jar = new JarFile(file)
        try
          jar
            .entries()
            .asScala
            .toList
            .collect {
              case entry if entry.getName.endsWith(".class") =>
                val stream = jar.getInputStream(entry)
                val bytes =
                  try stream.readAllBytes()
                  finally stream.close()
                s"${file.getName}!${entry.getName}" -> unknownMembersUsed(bytes)
            }
            .filter(_._2.nonEmpty)
        finally jar.close()
      } else if (file.isDirectory)
        sbt.io
          .PathFinder(file)
          .allPaths
          .get
          .filter(_.getName.endsWith(".class"))
          .map(found => found.getPath -> unknownMembersUsed(java.nio.file.Files.readAllBytes(found.toPath)))
          .filter(_._2.nonEmpty)
      else Seq.empty
    }

}
