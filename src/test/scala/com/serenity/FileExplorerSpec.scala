package com.serenity

import java.nio.file.{Files, Paths}

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.serenity.command.{Command, CommandCategory, CommandIntent, ViewIntent}
import com.serenity.keystroke.events.Enter
import com.serenity.rope.Balance
import com.serenity.state.manager.StateManager
import com.serenity.state.manager.StateManagerTestFacade.*
import com.serenity.state.models.*
import com.serenity.testkit.AwaitCondition.awaitValue
import com.serenity.testkit.{ReleasesStateManagers, SharedDictionary}
import com.serenity.ui.layout.{PanelContent, PanelPosition}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.typelevel.log4cats.slf4j.Slf4jFactory
import org.typelevel.log4cats.{LoggerFactory, LoggerName}

class FileExplorerSpec extends AnyFlatSpec with Matchers with ReleasesStateManagers:

  given Balance = Balance.default

  trait ExplorerFixture:
    given LoggerFactory[IO] = Slf4jFactory.create[IO]
    val logger              = LoggerFactory[IO].getLogger(using LoggerName("Test"))

    val sm: StateManager = acquire(
      StateManager
        .apply(logger, dictionaryCache = SharedDictionary.default)(using Balance.default, LoggerFactory[IO])
    )
      .unsafeRunSync()

  behavior of "File Explorer panel"

  // ── loadDirectoryTree ─────────────────────────────────────────────────────

  it should "pin a directory listing panel at the Left position" in new ExplorerFixture:
    sm.loadDirectoryTree(Paths.get("/repo"), List("src", "build.sbt")).unsafeRunSync()

    val state = sm.getCurrentState.unsafeRunSync()
    state.pinnedSurfaces should have size 1
    state.persisted.layout.workspaceTree.flatMap(_.positionForSurface(state.pinnedSurfaces.head.id)) shouldBe Some(
      PanelPosition.Left
    )

  it should "populate the listing with the provided file names" in new ExplorerFixture:
    sm.loadDirectoryTree(Paths.get("/repo"), List("src", "test", "build.sbt")).unsafeRunSync()

    val state   = sm.getCurrentState.unsafeRunSync()
    val content = state.pinnedSurfaces.head.content
    content match
      case SurfaceContent.DirectoryTree(tree, _, _) =>
        tree.rootPath shouldBe Paths.get("/repo")
        tree.entries(Paths.get("/repo")).map(_.name) shouldBe List("src", "test", "build.sbt")
      case other => fail(s"Expected DirectoryTree, got $other")

  it should "mark entries ending with '/' as directories" in new ExplorerFixture:
    sm.loadDirectoryTree(Paths.get("/repo"), List("src/", "build.sbt")).unsafeRunSync()

    val state = sm.getCurrentState.unsafeRunSync()
    val entries = state.pinnedSurfaces.head.content match
      case SurfaceContent.DirectoryTree(tree, _, _) => tree.entries(Paths.get("/repo"))
      case other                                    => fail(s"Expected DirectoryTree, got $other")

    entries.find(_.name == "src/").map(_.isDirectory) shouldBe Some(true)
    entries.find(_.name == "build.sbt").map(_.isDirectory) shouldBe Some(false)

  it should "replace an existing Left panel when called again" in new ExplorerFixture:
    sm.loadDirectoryTree(Paths.get("/old"), List("a.txt")).unsafeRunSync()
    sm.loadDirectoryTree(Paths.get("/new"), List("b.txt", "c.txt")).unsafeRunSync()

    val state = sm.getCurrentState.unsafeRunSync()
    state.pinnedSurfaces should have size 1
    state.pinnedSurfaces.head.content match
      case SurfaceContent.DirectoryTree(tree, _, _) =>
        tree.rootPath shouldBe Paths.get("/new")
        tree.entries(Paths.get("/new")).map(_.name) shouldBe List("b.txt", "c.txt")
      case other => fail(s"Expected DirectoryTree, got $other")

  it should "preserve non-explorer left panels when loading a directory tree" in new ExplorerFixture:
    sm.pinPanel(PanelContent.Outline(Nil), PanelPosition.Left, 20).unsafeRunSync()
    sm.loadDirectoryTree(Paths.get("/repo"), List("src")).unsafeRunSync()

    val state = sm.getCurrentState.unsafeRunSync()
    state.pinnedSurfaces should have size 2
    state.pinnedSurfaces.map(_.content).exists {
      case SurfaceContent.Outline(_, _, _, _) => true
      case _                                  => false
    } shouldBe true
    state.pinnedSurfaces.map(_.content).exists {
      case SurfaceContent.DirectoryTree(tree, _, _) if tree.rootPath == Paths.get("/repo") => true
      case _                                                                               => false
    } shouldBe true

  // ── selectFileInExplorer ──────────────────────────────────────────────────

  it should "set selectedPath in the directory listing to the given file" in new ExplorerFixture:
    sm.loadDirectoryTree(Paths.get("/repo"), List("src", "build.sbt")).unsafeRunSync()
    sm.selectFileInExplorer(Paths.get("/repo/build.sbt")).unsafeRunSync()

    val state = sm.getCurrentState.unsafeRunSync()
    state.pinnedSurfaces.head.content match
      case SurfaceContent.DirectoryTree(_, selectedPath, _) =>
        selectedPath shouldBe Some(Paths.get("/repo/build.sbt"))
      case other => fail(s"Expected DirectoryTree, got $other")

  it should "do nothing when no directory panel is pinned" in new ExplorerFixture:
    sm.selectFileInExplorer(Paths.get("/repo/build.sbt")).unsafeRunSync()
    sm.getCurrentState.unsafeRunSync().pinnedSurfaces shouldBe Nil

  it should "navigate into a selected directory when activated from the pinned explorer" in new ExplorerFixture:
    val rootDir   = TestTemp.directory("explorer-root")
    val childDir  = Files.createDirectory(rootDir.resolve("child"))
    val childFile = Files.createFile(childDir.resolve("nested.txt"))
    try
      sm.loadDirectoryTree(rootDir, List("child/")).unsafeRunSync()
      sm.selectFileInExplorer(childDir).unsafeRunSync()
      sm.executeCommand(
        Command.typed(
          "focus-explorer-panel",
          "Focus the explorer panel",
          CommandIntent.View(ViewIntent.FocusPanel(com.serenity.state.models.PanelId.Explorer)),
          CommandCategory.View
        )
      ).unsafeRunSync()

      sm.applyEvent(Enter).unsafeRunSync()

      val state = awaitValue(sm.getCurrentState)(
        _.pinnedSurfaces.exists(_.content match
          case SurfaceContent.DirectoryTree(tree, _, _) => tree.entries.contains(childDir)
          case _                                        => false)
      ).unsafeRunSync()
      state.pinnedSurfaces.head.content match
        case SurfaceContent.DirectoryTree(tree, selectedPath, _) =>
          tree.rootPath shouldBe rootDir
          tree.expandedPaths should contain(childDir)
          tree.entries.getOrElse(childDir, Nil).map(_.name) should contain("nested.txt")
          selectedPath shouldBe Some(childDir)
        case other => fail(s"Expected DirectoryTree, got $other")
    finally
      Files.deleteIfExists(childFile)
      Files.deleteIfExists(childDir)
      Files.deleteIfExists(rootDir)

  // ── dragFileToDirectory ───────────────────────────────────────────────────

  it should "move the source file into the target directory on the filesystem" in new ExplorerFixture:
    val srcDir  = TestTemp.directory("drag-src")
    val dstDir  = TestTemp.directory("drag-dst")
    val srcFile = Files.createFile(srcDir.resolve("hello.txt"))
    Files.writeString(srcFile, "content")
    try
      sm.dragFileToDirectory(srcFile, dstDir).unsafeRunSync()

      awaitValue(IO.blocking(Files.exists(dstDir.resolve("hello.txt"))))(identity).unsafeRunSync()
      Files.exists(srcFile) shouldBe false
      Files.exists(dstDir.resolve("hello.txt")) shouldBe true
      new String(Files.readAllBytes(dstDir.resolve("hello.txt"))) shouldBe "content"
    finally
      Files.deleteIfExists(dstDir.resolve("hello.txt"))
      Files.deleteIfExists(srcFile)
      Files.deleteIfExists(srcDir)
      Files.deleteIfExists(dstDir)

  it should "remove the moved file from the source directory listing panel" in new ExplorerFixture:
    val srcDir  = TestTemp.directory("drag-src2")
    val dstDir  = TestTemp.directory("drag-dst2")
    val srcFile = Files.createFile(srcDir.resolve("mover.txt"))
    try
      sm.loadDirectoryTree(srcDir, List("mover.txt", "keeper.txt")).unsafeRunSync()
      sm.dragFileToDirectory(srcFile, dstDir).unsafeRunSync()

      val state = awaitValue(sm.getCurrentState)(
        _.pinnedSurfaces.exists(_.content match
          case SurfaceContent.DirectoryTree(tree, _, _) =>
            !tree.entries.get(srcDir).exists(_.exists(_.name == "mover.txt"))
          case _ => false)
      ).unsafeRunSync()
      state.pinnedSurfaces.head.content match
        case SurfaceContent.DirectoryTree(tree, _, _) =>
          tree.entries(srcDir).map(_.name) should not contain "mover.txt"
          tree.entries(srcDir).map(_.name) should contain("keeper.txt")
        case other => fail(s"Expected DirectoryTree, got $other")
    finally
      Files.deleteIfExists(dstDir.resolve("mover.txt"))
      Files.deleteIfExists(srcFile)
      Files.deleteIfExists(srcDir)
      Files.deleteIfExists(dstDir)
