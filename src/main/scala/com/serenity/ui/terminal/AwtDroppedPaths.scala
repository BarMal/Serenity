package com.serenity.ui.terminal

import java.awt.datatransfer.{DataFlavor, Transferable}
import java.io.{BufferedReader, File, InputStream, Reader}
import java.nio.charset.StandardCharsets
import java.nio.file.Path

import scala.jdk.CollectionConverters.*
import scala.util.Using

import cats.syntax.either.*
import com.serenity.input.UriList

/** What an AWT drag onto the window asks the editor to open. A file manager offers its files as a Java file list, or on
  * some toolkits and bridges only as a `text/uri-list`, which can reach the drop as a string, a stream or a reader.
  */
object AwtDroppedPaths:

  private val UriListMimeType = "text/uri-list"

  /** The paths the drag carries: its file list, or failing that its URI list. A drag whose data cannot be read has none
    * -- the AWT calls here throw on a drag the source has already abandoned, which must not reach the caller.
    */
  def from(transferable: Transferable): List[Path] =
    fileList(transferable) match
      case Nil   => uriList(transferable)
      case paths => paths

  def offersPaths(flavors: Array[DataFlavor]): Boolean =
    flavors.exists(flavor => flavor.equals(DataFlavor.javaFileListFlavor) || isUriList(flavor))

  def describe(flavors: Array[DataFlavor]): String =
    if flavors.isEmpty then "Drag offers no flavors"
    else s"Drag offers: ${flavors.map(_.getMimeType).mkString(", ")}"

  private def isUriList(flavor: DataFlavor): Boolean = flavor.isMimeTypeEqual(UriListMimeType)

  private def dataFor(transferable: Transferable, flavor: DataFlavor): Option[AnyRef] =
    if transferable.isDataFlavorSupported(flavor) then
      Either.catchNonFatal(transferable.getTransferData(flavor)).toOption.flatMap(Option(_))
    else None

  private def fileList(transferable: Transferable): List[Path] =
    dataFor(transferable, DataFlavor.javaFileListFlavor).toList.flatMap {
      case files: java.util.List[?] => files.asScala.toList.collect { case file: File => file.toPath }
      case _                        => Nil
    }

  private def uriList(transferable: Transferable): List[Path] =
    transferable.getTransferDataFlavors
      .find(isUriList)
      .flatMap(dataFor(transferable, _))
      .flatMap(textOf)
      .toList
      .flatMap(UriList.paths)

  private def textOf(data: AnyRef): Option[String] =
    data match
      case text: String => Some(text)
      case stream: InputStream =>
        Either
          .catchNonFatal(Using.resource(stream)(open => new String(open.readAllBytes(), StandardCharsets.UTF_8)))
          .toOption
      case reader: Reader =>
        Either
          .catchNonFatal(Using.resource(new BufferedReader(reader))(_.lines().iterator().asScala.mkString("\n")))
          .toOption
      case _ => None
