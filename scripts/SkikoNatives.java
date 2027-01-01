import java.io.IOException;
import java.nio.file.DirectoryStream;
import java.nio.file.FileSystem;
import java.nio.file.FileSystems;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Moves the Skiko native libraries out of an assembled Serenity jar and into a directory that the app image ships
 * beside the jar (#2028). Run with the JDK that builds the image, so it behaves the same on every runner:
 *
 *   java scripts/SkikoNatives.java path/to/Serenity.jar path/to/natives linux-x64
 *
 * Skiko keeps its natives at the top of the jar, where nothing else has any, so the jar's own list decides what ships: a
 * library is copied into the directory unless its name says it is for another target. All of them (the other
 * architecture's dylib that the macOS runtime jar always carries and the .sha256 files too) are deleted from the jar.
 * The jar therefore holds no Mach-O binary for notarisation to inspect, and Skiko can only load the signed copy that
 * -Dskiko.library.path points at. On Windows the ICU data file icudtl.dat travels with the DLL: Skiko's native code
 * looks for it in the DLL's own directory.
 */
public final class SkikoNatives {
  private static final Pattern NATIVE_ENTRY =
      Pattern.compile(".*\\.(?:so|dylib|dll)(?:\\.sha256)?|icudtl\\.dat");

  private static final Pattern NAMED_TARGET = Pattern.compile("(?:linux|macos|windows)-(?:x64|arm64)(?=\\.)");

  /** Skiko loads the GPU backend and the window layer from libraries of their own, beside the one that holds Skia. */
  private static final List<String> FAMILIES = List.of("skiko", "skiko-ganesh", "skiko-platform");

  private SkikoNatives() {}

  public static void main(String[] args) throws IOException {
    if (args.length != 3) {
      System.err.println("usage: java SkikoNatives.java <Serenity.jar> <natives-dir> <target, e.g. linux-x64>");
      System.exit(2);
    }
    Path jar = Path.of(args[0]);
    Path natives = Path.of(args[1]);
    String target = args[2];
    boolean windows = target.startsWith("windows-");

    Files.createDirectories(natives);
    List<String> extracted = new ArrayList<>();
    List<String> removed = new ArrayList<>();

    try (FileSystem zip = FileSystems.newFileSystem(jar)) {
      List<Path> nativeEntries = new ArrayList<>();
      try (DirectoryStream<Path> root = Files.newDirectoryStream(zip.getPath("/"))) {
        for (Path entry : root) {
          String name = entry.getFileName().toString();
          if (NATIVE_ENTRY.matcher(name).matches()) {
            nativeEntries.add(entry);
          }
        }
      }
      for (Path entry : nativeEntries) {
        String name = entry.getFileName().toString();
        boolean library = !name.endsWith(".sha256") && !name.equals("icudtl.dat") && !isForAnotherTarget(name, target);
        boolean icuData = windows && name.equals("icudtl.dat");
        if (library || icuData) {
          Files.copy(entry, natives.resolve(name), StandardCopyOption.REPLACE_EXISTING);
          extracted.add(name);
        }
        Files.delete(entry);
        removed.add(name);
      }
    }

    List<String> missing = FAMILIES.stream()
        .map(family -> libraryFile(family, target))
        .filter(library -> !extracted.contains(library))
        .toList();
    if (!missing.isEmpty()) {
      System.err.println("Missing from " + jar + ": " + String.join(", ", missing) + "; was it assembled with"
          + " SERENITY_SKIKO_TARGET=" + target + "?");
      System.exit(1);
    }
    if (windows && !extracted.contains("icudtl.dat")) {
      System.err.println("icudtl.dat is missing from " + jar + "; the Windows Skiko DLL cannot load ICU without it.");
      System.exit(1);
    }
    System.out.println("Extracted to " + natives + ": " + String.join(", ", extracted));
    System.out.println("Removed from " + jar + ": " + String.join(", ", removed));
  }

  private static boolean isForAnotherTarget(String library, String target) {
    Matcher named = NAMED_TARGET.matcher(library);
    return named.find() && !named.group().equals(target);
  }

  private static String libraryFile(String family, String target) {
    if (target.startsWith("windows-")) {
      return family + "-" + target + ".dll";
    }
    return "lib" + family + "-" + target + (target.startsWith("macos-") ? ".dylib" : ".so");
  }
}
