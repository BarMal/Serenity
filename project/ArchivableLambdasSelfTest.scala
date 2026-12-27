import java.io.{ByteArrayOutputStream, File}
import java.nio.file.Files
import java.util.function.{Function => JFunction, Supplier}
import java.util.jar.{JarEntry, JarFile, JarOutputStream}

import scala.collection.JavaConverters._

import org.objectweb.asm.{ClassReader, ClassVisitor, ClassWriter, Handle, MethodVisitor, Opcodes, Type}

/** Regression guard for [[ArchivableLambdas]] (#2422): which lambda call sites it turns into plain `metafactory` ones,
  * which it leaves, and that what it turns still runs. Plain `require` assertions, as in `ModuleGraphSelfTest` --
  * `project/` sources have no test dependency of their own.
  */
object ArchivableLambdasSelfTest {

  private val Owner = "LambdaSites"

  private val altMetafactory = new Handle(
    Opcodes.H_INVOKESTATIC,
    "java/lang/invoke/LambdaMetafactory",
    "altMetafactory",
    "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;[Ljava/lang/Object;)Ljava/lang/invoke/CallSite;",
    false
  )

  private def static(name: String, descriptor: String) =
    new Handle(Opcodes.H_INVOKESTATIC, Owner, name, descriptor, false)

  /** One factory method per call site: `name()` returns the lambda that site makes, over `impl`. */
  final private case class Site(name: String, interface: String, method: String, args: Seq[AnyRef])

  private val supplier = "java/util/function/Supplier"
  private val function = "java/util/function/Function"

  private val serializableOnly =
    Site(
      "serializableOnly",
      supplier,
      "get",
      Seq(
        Type.getType("()Ljava/lang/Object;"),
        static("text", "()Ljava/lang/String;"),
        Type.getType("()Ljava/lang/String;"),
        Int.box(1)
      )
    )

  private val bridgeIsInstantiated =
    Site(
      "bridgeIsInstantiated",
      function,
      "apply",
      Seq(
        Type.getType("(Ljava/lang/Object;)Ljava/lang/Object;"),
        static("shout", "(Ljava/lang/String;)Ljava/lang/String;"),
        Type.getType("(Ljava/lang/String;)Ljava/lang/String;"),
        Int.box(5),
        Int.box(1),
        Type.getType("(Ljava/lang/String;)Ljava/lang/String;")
      )
    )

  private val otherBridge =
    Site(
      "otherBridge",
      function,
      "apply",
      Seq(
        Type.getType("(Ljava/lang/Object;)Ljava/lang/Object;"),
        static("shout", "(Ljava/lang/String;)Ljava/lang/String;"),
        Type.getType("(Ljava/lang/String;)Ljava/lang/String;"),
        Int.box(5),
        Int.box(1),
        Type.getType("(Ljava/lang/CharSequence;)Ljava/lang/String;")
      )
    )

  private val withMarker =
    Site(
      "withMarker",
      supplier,
      "get",
      Seq(
        Type.getType("()Ljava/lang/Object;"),
        static("text", "()Ljava/lang/String;"),
        Type.getType("()Ljava/lang/String;"),
        Int.box(3),
        Int.box(1),
        Type.getType("Ljava/lang/Cloneable;")
      )
    )

  private val notSerializable =
    Site(
      "notSerializable",
      supplier,
      "get",
      Seq(
        Type.getType("()Ljava/lang/Object;"),
        static("text", "()Ljava/lang/String;"),
        Type.getType("()Ljava/lang/String;"),
        Int.box(0)
      )
    )

  private val sites = Seq(serializableOnly, bridgeIsInstantiated, otherBridge, withMarker, notSerializable)

  /** A class with a factory method per site, and the static methods the lambdas call. */
  private def lambdaSites(): Array[Byte] = {
    val writer = new ClassWriter(ClassWriter.COMPUTE_MAXS | ClassWriter.COMPUTE_FRAMES)
    writer.visit(Opcodes.V17, Opcodes.ACC_PUBLIC, Owner, null, "java/lang/Object", null)
    def body(name: String, descriptor: String)(code: MethodVisitor => Unit): Unit = {
      val method = writer.visitMethod(Opcodes.ACC_PUBLIC | Opcodes.ACC_STATIC, name, descriptor, null, null)
      method.visitCode(); code(method); method.visitMaxs(0, 0); method.visitEnd()
    }
    body("text", "()Ljava/lang/String;") { m => m.visitLdcInsn("made"); m.visitInsn(Opcodes.ARETURN) }
    body("shout", "(Ljava/lang/String;)Ljava/lang/String;") { m =>
      m.visitVarInsn(Opcodes.ALOAD, 0)
      m.visitMethodInsn(Opcodes.INVOKEVIRTUAL, "java/lang/String", "toUpperCase", "()Ljava/lang/String;", false)
      m.visitInsn(Opcodes.ARETURN)
    }
    sites.foreach { site =>
      body(site.name, s"()L${site.interface};") { m =>
        m.visitInvokeDynamicInsn(site.method, s"()L${site.interface};", altMetafactory, site.args: _*)
        m.visitInsn(Opcodes.ARETURN)
      }
    }
    writer.visitEnd()
    writer.toByteArray
  }

  /** The bootstrap method each factory method's call site names, by factory. */
  private def bootstraps(bytes: Array[Byte]): Map[String, String] = {
    val found = scala.collection.mutable.Map.empty[String, String]
    new ClassReader(bytes).accept(
      new ClassVisitor(Opcodes.ASM9) {
        override def visitMethod(access: Int, name: String, d: String, s: String, e: Array[String]): MethodVisitor =
          new MethodVisitor(Opcodes.ASM9) {
            override def visitInvokeDynamicInsn(n: String, d: String, bootstrap: Handle, args: AnyRef*): Unit =
              found(name) = bootstrap.getName
          }
      },
      0
    )
    found.toMap
  }

  private def loaded(bytes: Array[Byte]): Class[_] =
    new ClassLoader(getClass.getClassLoader) {
      def define(): Class[_] = defineClass(Owner, bytes, 0, bytes.length)
    }.define()

  private def made(owner: Class[_], factory: String): AnyRef = owner.getMethod(factory).invoke(null)

  def run(): Unit = {
    val (rewritten, counts) = ArchivableLambdas.rewriteClass(lambdaSites())
    val sitesNow            = bootstraps(rewritten)
    require(sitesNow("serializableOnly") == "metafactory", s"a serializable-only lambda was not made plain: $sitesNow")
    require(
      sitesNow("bridgeIsInstantiated") == "metafactory",
      s"a lambda whose one bridge is its instantiated type was not made plain: $sitesNow"
    )
    require(sitesNow("otherBridge") == "altMetafactory", s"a lambda with another bridge was made plain: $sitesNow")
    require(sitesNow("withMarker") == "altMetafactory", s"a lambda with a marker interface was made plain: $sitesNow")
    require(sitesNow("notSerializable") == "altMetafactory", s"a site with no flag to drop was changed: $sitesNow")
    require(counts == ArchivableLambdas.Counts(converted = 2, kept = 3, unreadable = 0), s"counts were $counts")

    val owner = loaded(rewritten)
    require(
      made(owner, "serializableOnly").asInstanceOf[Supplier[String]].get() == "made",
      "a plain lambda did not run"
    )
    require(
      made(owner, "bridgeIsInstantiated").asInstanceOf[JFunction[String, String]].apply("quiet") == "QUIET",
      "a plain lambda that had a bridge did not run"
    )
    require(
      !made(owner, "serializableOnly").isInstanceOf[java.io.Serializable],
      "a plain lambda is still Serializable, so it was not the plain factory that made it"
    )

    val (untouched, none) = ArchivableLambdas.rewriteClass(Array[Byte](1, 2, 3))
    require(untouched.sameElements(Array[Byte](1, 2, 3)), "bytes that are not a class were changed")
    require(none == ArchivableLambdas.Counts(0, 0, 1), s"bytes that are not a class were counted as $none")

    jarKeepsEverythingElse()
    treeKeepsEverythingElse()
    patchChangesOnlyItsEntries()
    licencesDecide()
    sbomSaysWhatChanged()
  }

  /** The SBOM keeps every component's upstream identity and says, for exactly the rewritten ones, how they changed. */
  private def sbomSaysWhatChanged(): Unit = {
    val bom =
      """{"bomFormat":"CycloneDX","components":[""" +
        """{"group":"org","name":"apache","version":"1.0","purl":"pkg:maven/org/apache@1.0","modified":false},""" +
        """{"group":"org","name":"mozilla","version":"1.0","purl":"pkg:maven/org/mozilla@1.0","modified":false}]}"""
    val marked = ArchivableLambdas.withPedigree(bom, Seq("org:apache"))
    require(marked == ArchivableLambdas.withPedigree(bom, Seq("org:apache")), "marking the SBOM was not deterministic")
    import sjsonnew.shaded.scalajson.ast.unsafe._
    val components = sjsonnew.support.scalajson.unsafe.Parser.parseUnsafe(marked) match {
      case JObject(fields) =>
        fields.collectFirst { case JField("components", JArray(items)) => items.toList }.getOrElse(Nil)
      case _ => Nil
    }
    def field(value: JValue, name: String): Option[JValue] = value match {
      case JObject(fields) => fields.collectFirst { case JField(`name`, found) => found }
      case _               => None
    }
    def named(name: String) =
      components.find(c => field(c, "name").contains(JString(name))).getOrElse(sys.error(s"$name is gone"))
    val apache  = named("apache")
    val mozilla = named("mozilla")
    require(
      field(apache, "purl").contains(JString("pkg:maven/org/apache@1.0")),
      "the rewritten component lost its purl"
    )
    require(field(apache, "modified").contains(JTrue), "the rewritten component is not marked modified")
    val pedigree = field(apache, "pedigree").getOrElse(sys.error("the rewritten component has no pedigree"))
    require(
      field(pedigree, "patches").exists {
        case JArray(patches) => patches.toList.exists(patch => field(patch, "type").contains(JString("unofficial")))
        case _               => false
      },
      "the pedigree has no unofficial patch"
    )
    require(
      field(pedigree, "notes").exists { case JString(text) => text.contains("metafactory"); case _ => false },
      "the pedigree does not say what changed"
    )
    require(
      field(mozilla, "pedigree").isEmpty && field(mozilla, "modified").contains(JFalse),
      "an unchanged component was marked"
    )
  }

  /** Only code whose licence asks nothing of a modified copy but notice is rewritten; every other module ships as it
    * was built (#2422).
    */
  private def licencesDecide(): Unit = {
    val rewritable = Seq(
      "Apache-2.0",
      "MIT",
      "BSD-2-Clause",
      "BSD-3-Clause",
      "Unicode-3.0",
      "MIT AND BSD-3-Clause",
      "Apache-2.0 (used under this option of Apache-2.0 OR LGPL-2.1-or-later)"
    )
    rewritable.foreach(licence => require(ArchivableLambdas.rewritable(licence), s"$licence was not rewritable"))
    val kept = Seq(
      "MPL-2.0",
      "LGPL-2.1-only",
      "EPL-2.0",
      "GPL-3.0-or-later",
      "MIT AND MPL-2.0",
      "",
      "Apache-2.0 OR GPL",
      "LGPL-2.1-only (used under this option of EPL-2.0 OR LGPL-2.1-only)"
    )
    kept.foreach(licence => require(!ArchivableLambdas.rewritable(licence), s"$licence was rewritable"))

    val registry = Map("org:apache" -> "Apache-2.0", "org:mozilla" -> "MPL-2.0")
    require(ArchivableLambdas.licenceOf(registry, "org:apache") == Right("Apache-2.0"), "a registered module's licence")
    require(
      ArchivableLambdas.licenceOf(registry, "org:unknown").isLeft,
      "a module with no registry row was not refused"
    )
    classpathFollowsLicences(registry)
  }

  private def jarOf(folder: java.nio.file.Path, name: String): File = {
    val jar = folder.resolve(name).toFile
    val out = new JarOutputStream(Files.newOutputStream(jar.toPath))
    try { out.putNextEntry(new JarEntry(s"$Owner.class")); out.write(lambdaSites()); out.closeEntry() }
    finally out.close()
    jar
  }

  private def module(jar: File, organization: String, name: String): sbt.Attributed[File] =
    sbt.Attributed.blank(jar).put(sbt.Keys.moduleID.key, sbt.ModuleID(organization, name, "1.0"))

  /** A classpath is rewritten module by module: an Apache jar is, a Mozilla one ships as the same file, and a jar the
    * registry does not know stops the build.
    */
  private def classpathFollowsLicences(registry: Map[String, String]): Unit = {
    val folder = Files.createTempDirectory("archivable-lambdas-classpath")
    try {
      val apache  = module(jarOf(folder, "apache.jar"), "org", "apache")
      val mozilla = module(jarOf(folder, "mozilla.jar"), "org", "mozilla")
      val work    = folder.resolve("work").toFile
      ArchivableLambdas.rewriteClasspath(Seq(apache, mozilla), registry, Set.empty, work) match {
        case Left(reason) => sys.error(s"a known classpath was refused: $reason")
        case Right(plan) =>
          require(plan.changed == Seq("org:apache"), s"the changed modules were ${plan.changed}")
          require(plan.classpath(1).data == mozilla.data, "the Mozilla jar was not shipped as the same file")
          require(plan.classpath(1).get(sbt.Keys.moduleID.key).isDefined, "the Mozilla jar lost its module")
          require(plan.classpath.head.data != apache.data, "the Apache jar was not rewritten")
          require(
            plan.classpath.head.get(sbt.Keys.moduleID.key).map(_.name) == Some("apache"),
            "the rewritten jar lost its module"
          )
          val rewritten = new JarFile(plan.classpath.head.data)
          try {
            val stream = rewritten.getInputStream(rewritten.getEntry(s"$Owner.class"))
            val bytes =
              try { val b = new ByteArrayOutputStream(); stream.transferTo(b); b.toByteArray }
              finally stream.close()
            require(bootstraps(bytes)("serializableOnly") == "metafactory", "the Apache jar's class was not rewritten")
          } finally rewritten.close()
      }
      require(
        ArchivableLambdas.changedModules(Seq(apache, mozilla), registry) == Right(Seq("org:apache")),
        "the dry run did not name exactly the Apache module"
      )
      val stranger = module(jarOf(folder, "stranger.jar"), "org", "unknown")
      require(ArchivableLambdas.changedModules(Seq(stranger), registry).isLeft, "the dry run let an unknown module by")
      require(
        ArchivableLambdas
          .rewriteClasspath(Seq(stranger), registry, Set.empty, work, ArchivableLambdas.UnknownModules.Kept)
          .map(_.classpath.map(_.data)) == Right(Seq(stranger.data)),
        "a test classpath did not keep a module the registry lacks as the same file"
      )
      require(
        ArchivableLambdas.rewriteClasspath(Seq(stranger), registry, Set.empty, work).isLeft,
        "a jar whose module has no registry row was not refused"
      )
    } finally sbt.IO.delete(folder.toFile)
  }

  /** A class directory is copied file by file, each class rewritten and every other file as it was. */
  private def treeKeepsEverythingElse(): Unit = {
    val folder = Files.createTempDirectory("archivable-lambdas-tree")
    try {
      val from = folder.resolve("from")
      Files.createDirectories(from.resolve("nested"))
      Files.write(from.resolve("nested").resolve(s"$Owner.class"), lambdaSites())
      Files.write(from.resolve("notes.txt"), "kept as is".getBytes("UTF-8"))
      val to     = folder.resolve("to")
      val counts = ArchivableLambdas.rewriteTree(from.toFile, to.toFile)
      require(counts.converted == 2 && counts.kept == 3, s"the tree's counts were $counts")
      require(
        new String(Files.readAllBytes(to.resolve("notes.txt")), "UTF-8") == "kept as is",
        "a resource in the tree changed"
      )
      require(
        bootstraps(Files.readAllBytes(to.resolve("nested").resolve(s"$Owner.class")))(
          "serializableOnly"
        ) == "metafactory",
        "the tree's class was not rewritten"
      )
    } finally sbt.IO.delete(folder.toFile)
  }

  /** A module's patch changes the entries it names and no other, and a jar without one of them stops the build. */
  private def patchChangesOnlyItsEntries(): Unit = {
    val folder = Files.createTempDirectory("archivable-lambdas-patch")
    try {
      val in  = jarOf(folder, "in.jar")
      val out = folder.resolve("out.jar").toFile
      val patched =
        ArchivableLambdas.rewriteJar(in, out, ArchivableLambdas.Patch(Set(s"$Owner.class"), _ => Array[Byte](1, 2, 3)))
      require(patched == ArchivableLambdas.Counts(0, 0, 1), s"the patch was not applied to its class: $patched")
      val absent = ArchivableLambdas.Patch(Set("Gone.class"), identity)
      require(
        scala.util
          .Try(ArchivableLambdas.rewriteJar(in, out, absent))
          .failed
          .toOption
          .exists(_.getMessage.contains("Gone")),
        "a patch whose class is missing from the jar did not stop the build"
      )
    } finally sbt.IO.delete(folder.toFile)
  }

  /** A jar keeps every entry, in order, with every byte that is not a rewritten class as it was. */
  private def jarKeepsEverythingElse(): Unit = {
    val folder = Files.createTempDirectory("archivable-lambdas")
    try {
      val in  = folder.resolve("in.jar").toFile
      val out = folder.resolve("out.jar").toFile
      val entries = Seq(
        "META-INF/MANIFEST.MF" -> "Manifest-Version: 1.0\n".getBytes("UTF-8"),
        s"$Owner.class"        -> lambdaSites(),
        "NOTICE.txt"           -> "kept as is".getBytes("UTF-8")
      )
      val jar = new JarOutputStream(Files.newOutputStream(in.toPath))
      try
        entries.foreach {
          case (name, bytes) => jar.putNextEntry(new JarEntry(name)); jar.write(bytes); jar.closeEntry()
        }
      finally jar.close()

      val counts = ArchivableLambdas.rewriteJar(in, out)
      require(counts.converted == 2 && counts.kept == 3, s"the jar's counts were $counts")
      val written = new JarFile(out)
      try {
        val names = written.entries().asScala.map(_.getName).toList
        require(names == entries.map(_._1).toList, s"the jar's entries changed: $names")
        def bytes(name: String): Array[Byte] = {
          val stream = written.getInputStream(written.getEntry(name))
          try { val buffer = new ByteArrayOutputStream(); stream.transferTo(buffer); buffer.toByteArray }
          finally stream.close()
        }
        require(bytes("NOTICE.txt").sameElements(entries(2)._2), "a resource's bytes changed")
        require(bytes("META-INF/MANIFEST.MF").sameElements(entries.head._2), "the manifest changed")
        require(
          bootstraps(bytes(s"$Owner.class"))("serializableOnly") == "metafactory",
          "the jar's class was not rewritten"
        )
      } finally written.close()
    } finally sbt.IO.delete(folder.toFile)
  }

}
