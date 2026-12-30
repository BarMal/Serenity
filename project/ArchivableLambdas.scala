import java.io.{ByteArrayOutputStream, File}
import java.nio.file.Files
import java.util.jar.{JarEntry, JarFile, JarOutputStream}

import scala.collection.JavaConverters._
import scala.util.Try

import org.objectweb.asm.{ClassReader, ClassVisitor, ClassWriter, Handle, MethodVisitor, Opcodes}

/** Makes the assembled jar's lambdas ones the JDK's AOT cache can keep (#2422).
  *
  * Scala builds every lambda through `LambdaMetafactory.altMetafactory`, asking for a `Serializable` lambda and, often,
  * a bridge method. JDK 25's AOT cache archives only lambdas made by `metafactory`, so a cached launch still spins
  * thousands of lambda classes, most of the start-up time the cache leaves (870 against 1367 ms to the first frame, in
  * the container). A call site is made plain only where plain is the same lambda but for being serializable: its only
  * flag is `FLAG_SERIALIZABLE`, or it also asks for one bridge whose type is the lambda's instantiated type, which the
  * plain factory's own method already has. Every other site, and every class this ASM cannot read, is left as it was.
  * What is lost is Java serialization of those closures, which the editor never does.
  */
object ArchivableLambdas {

  final case class Counts(converted: Int, kept: Int, unreadable: Int) {
    def +(other: Counts): Counts =
      Counts(converted + other.converted, kept + other.kept, unreadable + other.unreadable)
  }

  object Counts {
    val Zero: Counts = Counts(0, 0, 0)
  }

  /** Licences that let a modified copy ship with nothing more than a notice of the change (#2422). Copyleft code (LGPL,
    * EPL, MPL) ships as it was built, so no question of offering its modified source arises.
    */
  private val RewritableLicences = Set("Apache-2.0", "MIT", "BSD-2-Clause", "BSD-3-Clause", "Unicode-3.0")

  /** Whether a module under `licence`, as third-party/modules.tsv states it, may be rewritten: every licence the
    * expression joins with AND is rewritable. A row that names its option of a choice ("X (used under this option of X
    * OR Y)") is read as the option it uses.
    */
  def rewritable(licence: String): Boolean = {
    val used = licence.split(" \\(", 2).head.trim
    used.nonEmpty && !used.contains(" OR ") && used.split(" AND ").forall(id => RewritableLicences(id.trim))
  }

  /** The licence the registry gives `module` ("organization:name"), or why there is none. */
  def licenceOf(registry: Map[String, String], module: String): Either[String, String] =
    registry
      .get(module)
      .toRight(s"$module has no row in third-party/modules.tsv, so whether it may be rewritten is unknown")

  /** third-party/modules.tsv as module to licence. */
  def registry(modulesTsv: File): Map[String, String] =
    Files
      .readAllLines(modulesTsv.toPath, java.nio.charset.StandardCharsets.UTF_8)
      .asScala
      .filterNot(line => line.trim.isEmpty || line.startsWith("#"))
      .map(_.split("\t", -1))
      .collect { case row if row.length > 1 => row(0) -> row(1) }
      .toMap

  private val Serializable = 1
  private val Bridges      = 4

  private val metafactory = new Handle(
    Opcodes.H_INVOKESTATIC,
    "java/lang/invoke/LambdaMetafactory",
    "metafactory",
    "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/invoke/MethodType;Ljava/lang/invoke/MethodHandle;Ljava/lang/invoke/MethodType;)Ljava/lang/invoke/CallSite;",
    false
  )

  private def isAltMetafactory(bootstrap: Handle): Boolean =
    bootstrap.getOwner == "java/lang/invoke/LambdaMetafactory" && bootstrap.getName == "altMetafactory"

  /** Whether `altMetafactory`'s arguments ask for nothing `metafactory` would not give, bar serializability. */
  private def plainButSerializable(args: Seq[AnyRef]): Boolean =
    args match {
      case Seq(_, _, _, flags: Integer) =>
        flags.intValue == Serializable
      case Seq(_, _, instantiated, flags: Integer, count: Integer, bridge) =>
        flags.intValue == (Serializable | Bridges) && count.intValue == 1 && bridge == instantiated
      case _ => false
    }

  /** The class with its plain-but-serializable lambda sites made plain, and what was done; bytes ASM cannot read are
    * returned as they were.
    */
  def rewriteClass(bytes: Array[Byte]): (Array[Byte], Counts) =
    Try(new ClassReader(bytes)).toOption match {
      case None => (bytes, Counts(0, 0, 1))
      case Some(reader) =>
        var counts = Counts.Zero
        val writer = new ClassWriter(reader, 0)
        val result = Try {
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
                  override def visitInvokeDynamicInsn(
                    name: String,
                    descriptor: String,
                    bootstrap: Handle,
                    args: AnyRef*
                  ): Unit =
                    if (isAltMetafactory(bootstrap) && plainButSerializable(args)) {
                      counts = counts.copy(converted = counts.converted + 1)
                      super.visitInvokeDynamicInsn(name, descriptor, metafactory, args.take(3): _*)
                    } else {
                      if (isAltMetafactory(bootstrap)) counts = counts.copy(kept = counts.kept + 1)
                      super.visitInvokeDynamicInsn(name, descriptor, bootstrap, args: _*)
                    }
                }
            },
            0
          )
          writer.toByteArray
        }
        result.toOption match {
          case Some(rewritten) if counts.converted > 0 => (rewritten, counts)
          case Some(_)                                 => (bytes, counts)
          case None                                    => (bytes, Counts(0, 0, 1))
        }
    }

  /** A change to the classes of one module beside its lambdas: `entries` are the jar entries it applies to, all of
    * which the jar must have.
    */
  final case class Patch(entries: Set[String], change: Array[Byte] => Array[Byte])

  object Patch {
    val none: Patch = Patch(Set.empty, identity)
  }

  /** Writes `in` to `out` entry by entry, in order, with `patch` applied, each class's lambda sites rewritten and every
    * other byte as it was.
    */
  def rewriteJar(in: File, out: File, patch: Patch = Patch.none): Counts = {
    val source = new JarFile(in)
    try {
      val missing = patch.entries.filter(source.getEntry(_) == null)
      if (missing.nonEmpty) sys.error(s"${in.getName} has no ${missing.toList.sorted.mkString(", ")} to change")
      val target = new JarOutputStream(Files.newOutputStream(out.toPath))
      try
        source.entries().asScala.foldLeft(Counts.Zero) { (counts, entry) =>
          val original = read(source, entry)
          val bytes    = if (patch.entries(entry.getName)) patch.change(original) else original
          val (written, found) =
            if (entry.getName.endsWith(".class") && !entry.getName.startsWith("META-INF/")) rewriteClass(bytes)
            else (bytes, Counts.Zero)
          val copy = new JarEntry(entry.getName)
          copy.setTime(entry.getTime)
          target.putNextEntry(copy)
          target.write(written)
          target.closeEntry()
          counts + found
        }
      finally target.close()
    } finally source.close()
  }

  /** Copies the directory `from` to `to` file by file, each class rewritten and every other file as it was. */
  def rewriteTree(from: File, to: File): Counts = {
    val walk = Files.walk(from.toPath)
    try
      walk.iterator().asScala.filter(Files.isRegularFile(_)).foldLeft(Counts.Zero) { (counts, path) =>
        val target = to.toPath.resolve(from.toPath.relativize(path))
        Files.createDirectories(target.getParent)
        val bytes = Files.readAllBytes(path)
        val (written, found) =
          if (path.toString.endsWith(".class")) rewriteClass(bytes) else (bytes, Counts.Zero)
        Files.write(target, written)
        counts + found
      }
    finally walk.close()
  }

  /** What [[rewriteClasspath]] does with a jar the registry has no row for: the packaged jar refuses it, so a new
    * dependency is not rewritten before its licence is read; a test classpath, whose test-only libraries never ship,
    * keeps it as it is.
    */
  sealed trait UnknownModules

  object UnknownModules {
    case object Refused extends UnknownModules
    case object Kept    extends UnknownModules
  }

  /** A classpath whose entries were rewritten where their licence allows, the modules ("organization:name") that
    * changed, and what was done in all.
    */
  final case class Plan(classpath: Seq[sbt.Attributed[File]], changed: Seq[String], counts: Counts)

  /** Rewrites, under `work`, each jar of a module whose registry licence is [[rewritable]] and each of `ownDirectories`
    * (Serenity's own classes); every other entry is kept as the same file. A jar of a module the registry does not know
    * is refused, so a new dependency cannot be rewritten before its licence is read. `patches` are by module.
    */
  def rewriteClasspath(
    classpath: Seq[sbt.Attributed[File]],
    registry: Map[String, String],
    ownDirectories: Set[File],
    work: File,
    unknownModules: UnknownModules = UnknownModules.Refused,
    patches: Map[String, Patch] = Map.empty
  ): Either[String, Plan] =
    classpath.zipWithIndex.foldLeft[Either[String, Plan]](Right(Plan(Seq.empty, Seq.empty, Counts.Zero))) {
      case (Left(reason), _) => Left(reason)
      case (Right(plan), (entry, index)) =>
        val file   = entry.data
        val module = entry.get(sbt.Keys.moduleID.key).map(id => s"${id.organization}:${id.name}")
        def kept   = Right(plan.copy(classpath = plan.classpath :+ entry))
        def rewritten(copy: File, counts: Counts, changed: Option[String]) =
          Right(
            Plan(
              plan.classpath :+ sbt.Attributed(copy)(entry.metadata),
              plan.changed ++ changed.filter(_ => counts.converted > 0),
              plan.counts + counts
            )
          )
        if (file.isDirectory && ownDirectories(file)) {
          val copy = new File(work, s"$index-${file.getName}")
          rewritten(copy, rewriteTree(file, copy), None)
        } else
          module match {
            case Some(key) if file.getName.endsWith(".jar") =>
              licenceOf(registry, key) match {
                case Left(_) if unknownModules == UnknownModules.Kept => kept
                case Left(reason)                                     => Left(reason)
                case Right(licence) if rewritable(licence) =>
                  work.mkdirs()
                  val copy = new File(work, s"$index-${file.getName}")
                  rewritten(copy, rewriteJar(file, copy, patches.getOrElse(key, Patch.none)), Some(key))
                case Right(_) => kept
              }
            case _ => kept
          }
    }

  /** What rewriting `jar` would do, without writing anything. */
  def countJar(jar: File): Counts = {
    val source = new JarFile(jar)
    try
      source.entries().asScala.foldLeft(Counts.Zero) { (counts, entry) =>
        if (entry.getName.endsWith(".class") && !entry.getName.startsWith("META-INF/"))
          counts + rewriteClass(read(source, entry))._2
        else counts
      }
    finally source.close()
  }

  /** The modules of `classpath` that [[rewriteClasspath]] would change, in classpath order, worked out without writing:
    * what the third-party notices and the SBOM say was modified.
    */
  def changedModules(classpath: Seq[sbt.Attributed[File]], registry: Map[String, String]): Either[String, Seq[String]] =
    classpath.foldLeft[Either[String, Seq[String]]](Right(Seq.empty)) {
      case (Left(reason), _) => Left(reason)
      case (Right(changed), entry) =>
        entry.get(sbt.Keys.moduleID.key).map(id => s"${id.organization}:${id.name}") match {
          case Some(key) if entry.data.getName.endsWith(".jar") =>
            licenceOf(registry, key).map { licence =>
              if (rewritable(licence) && countJar(entry.data).converted > 0) changed :+ key else changed
            }
          case _ => Right(changed)
        }
    }

  /** The changes a module's classes get beside their lambdas, by module, and what the notices and SBOM say of each. */
  val ModulePatches: Map[String, Patch] = Map(
    QuietCatsEffect.Module       -> QuietCatsEffect.patch,
    LazyValsWithoutUnsafe.Module -> LazyValsWithoutUnsafe.patch
  )

  val ModuleNotices: Map[String, String] = Map(
    QuietCatsEffect.Module       -> QuietCatsEffect.Notice,
    LazyValsWithoutUnsafe.Module -> LazyValsWithoutUnsafe.Notice
  )

  /** What the SBOM's pedigree says of a rewritten component. */
  val PedigreeNotes: String =
    "Build-time bytecode rewrite: Scala serializable lambdas changed from LambdaMetafactory.altMetafactory to " +
      "metafactory, dropping Java serializability, so the JDK AOT cache can keep them; see project/ArchivableLambdas.scala"

  /** The CycloneDX document `bom` with each component of `rewritten` ("group:name") marked modified and given a
    * pedigree saying how (#2422). Its purl and hashes stay the upstream artifact's, which is what identifies it. With
    * nothing rewritten the document is returned as it was.
    */
  def withPedigree(bom: String, rewritten: Seq[String]): String =
    if (rewritten.isEmpty) bom
    else {
      import sjsonnew.shaded.scalajson.ast.unsafe._
      val wanted = rewritten.toSet
      def text(fields: Array[JField], name: String): String =
        fields.collectFirst { case JField(`name`, JString(value)) => value }.getOrElse("")
      def marked(component: JValue): JValue = component match {
        case JObject(fields) if wanted(s"${text(fields, "group")}:${text(fields, "name")}") =>
          val key   = s"${text(fields, "group")}:${text(fields, "name")}"
          val notes = ModuleNotices.get(key).fold(PedigreeNotes)(notice => s"$PedigreeNotes; $notice")
          val pedigree = JObject(
            Array(
              JField("patches", JArray(Array[JValue](JObject(Array(JField("type", JString("unofficial"))))))),
              JField("notes", JString(notes))
            )
          )
          val kept = fields.filterNot(field => field.field == "modified" || field.field == "pedigree")
          JObject(kept ++ Array(JField("modified", JTrue), JField("pedigree", pedigree)))
        case other => other
      }
      sjsonnew.support.scalajson.unsafe.Parser.parseUnsafe(bom) match {
        case JObject(fields) =>
          val updated = fields.map {
            case JField("components", JArray(items)) => JField("components", JArray(items.map(marked)))
            case other                               => other
          }
          sjsonnew.support.scalajson.unsafe.PrettyPrinter(JObject(updated))
        case _ => sys.error("the SBOM is not a JSON object")
      }
    }

  private def read(jar: JarFile, entry: JarEntry): Array[Byte] = {
    val stream = jar.getInputStream(entry)
    try {
      val buffer = new ByteArrayOutputStream()
      stream.transferTo(buffer)
      buffer.toByteArray
    } finally stream.close()
  }

}
