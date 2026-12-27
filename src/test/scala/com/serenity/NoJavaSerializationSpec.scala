package com.serenity

import java.nio.file.{Files, Paths}

import scala.jdk.CollectionConverters.*
import scala.util.Using

import com.serenity.testkit.SourcePaths
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The packaged jar's lambdas are not `Serializable` (#2422): `project/ArchivableLambdas` makes them plain so the AOT
  * cache can keep them, which is sound only while the editor never serializes an object with Java serialization. A
  * closure written through an object stream would fail at run time in the package and nowhere else, so main may not
  * start doing it.
  */
final class NoJavaSerializationSpec extends AnyFlatSpec with Matchers:

  private val Main = Paths.get("src", "main", "scala")

  private def filesMentioning(pattern: String): List[String] =
    val regex = pattern.r
    Using
      .resource(Files.walk(Main))(_.iterator().asScala.filter(_.toString.endsWith(".scala")).toList.sorted)
      .filter(path => regex.findFirstIn(Files.readString(path)).isDefined)
      .map(path => SourcePaths.relative(Main, path))

  "Main" should "write and read no object with Java serialization, so no closure needs to be Serializable" in {
    filesMentioning(
      """\bObject(Output|Input)Stream\b|\bSerializedLambda\b|\bwriteReplace\b|\$deserializeLambda\$"""
    ) shouldBe
      Nil
  }
