//| moduleDeps: [Errors.scala, Path.scala, Process.scala, ZipSource.scala]
package safe_os

import java.io.{InputStream, OutputStream}
import language.experimental.captureChecking

object IO extends caps.SharedCapability:
  /** Returns the path to the current working directory. */
  def pwd: Path = Path.fromOs(os.pwd)

  /* * Validate and construct a SubPath from a string . */
  def subPath (s: String): SubPath =
    try new SubPath (os.SubPath(s))
    catch case _ =>
      throw SafeOsError.PathEscapementError(s)

  // =======================================================================
  // Atomic Operations
  // =======================================================================
  
  /** Reads the entire file into a String at once. */
  def read(path: ReadOnlyPath^): String = os.read(path.underlying)
  
  /** Reads the entire file into a Byte Array at once. */
  def readBytes(path: ReadOnlyPath^): Array[Byte] = os.read.bytes(path.underlying)

  /** Reads a bundled resource into a Byte Array at once. */
  def readBytes(path: os.ResourcePath): Array[Byte] = os.read.bytes(path)
  
  /** Writes a string to a file, creating it if necessary. */
  def write(path: Path^, data: String, createFolders: Boolean = false): Unit =
    os.write(path.underlying, data, createFolders = createFolders)

  /** Appends data to a file, creating folders if needed. */
  def append(target: Path^, data: os.Source, perms: os.PermSet = null, createFolders: Boolean = false): Unit =
    os.write.append(target.underlying, data, perms, createFolders)

  /** Overwrites a file with a string. */
  def writeOver(path: Path^, data: String, createFolders: Boolean = false): Unit =
    os.write.over(path.underlying, data, createFolders = createFolders)

  /** Overwrites a file with bytes. */
  def writeOver(path: Path^, data: Array[Byte], createFolders: Boolean): Unit =
    os.write.over(path.underlying, data, createFolders = createFolders)

  /** Truncates a file to the requested size. */
  def truncate(path: Path^, size: Long): Unit =
    os.truncate(path.underlying, size)


  // =======================================================================
  // Continuous Operations
  // =======================================================================

  /**
   * Reads a file in chunks.
   */
  def readChunks[T](path: ReadOnlyPath^, chunkSize: Int)(body: os.Generator[(Array[Byte], Int)]^ => T): T = {
    val generator = os.read.chunks(path.underlying, chunkSize)
    // In a real implementation, you'd wrap the Generator to be CC safe.
    body(generator)
  }

  /**
   * Reads a file line-by-line.
   */
  def readLines[T](path: ReadOnlyPath^)(body: os.Generator[String]^ => T): T =
    body(os.read.lines.stream(path.underlying))

  /** Streams file contents to a consumer without buffering the whole file. */
  def readStream[T](path: ReadOnlyPath^)(body: geny.Readable^ => T): T =
    body(os.read.stream(path.underlying))

  /** Returns the direct children of a folder. */
  def list(path: Path^): IndexedSeq[Path^{path}] =
    os.list(path.underlying).map(Path.fromOs)

  /** Returns the direct children of a folder, optionally disabling sorting. */
  def list(path: Path^, sort: Boolean): IndexedSeq[Path^{path}] =
    os.list(path.underlying, sort = sort).map(Path.fromOs)

  /** Streams the direct children of a folder without accumulating them. */
  def listStream[T](path: Path^)(body: os.Generator[Path^{path}]^ => T): T =
    body(os.list.stream(path.underlying).map(Path.fromOs))

  /** Recursively walks a folder tree. */
  def walk(
      path: Path^,
      preOrder: Boolean = true,
      followLinks: Boolean = false,
      maxDepth: Int = Int.MaxValue,
      includeTarget: Boolean = false
  ): IndexedSeq[Path^{path}] =
    walk(path, skip = (_: Path^) => false, preOrder = preOrder, followLinks = followLinks, maxDepth = maxDepth, includeTarget = includeTarget)

  def walk(
      path: Path^,
      skip: Path^ => Boolean,
      preOrder: Boolean,
      followLinks: Boolean,
      maxDepth: Int,
      includeTarget: Boolean
  ): IndexedSeq[Path^{path}] =
    os.walk(
      path.underlying,
      skip = p => skip(Path.fromOs(p)),
      preOrder = preOrder,
      followLinks = followLinks,
      maxDepth = maxDepth,
      includeTarget = includeTarget
    ).map(Path.fromOs)

  /** Recursively walks a folder tree and includes metadata for each path. */
  def walkAttrs(
      path: Path^,
      skip: (Path^, os.StatInfo) => Boolean = (_, _) => false,
      preOrder: Boolean = true,
      followLinks: Boolean = false,
      maxDepth: Int = Int.MaxValue,
      includeTarget: Boolean = false
  ): IndexedSeq[(Path^{path}, os.StatInfo)] =
    os.walk.attrs(
      path.underlying,
      skip = (p, stat) => skip(Path.fromOs(p), stat),
      preOrder = preOrder,
      followLinks = followLinks,
      maxDepth = maxDepth,
      includeTarget = includeTarget
    ).map { (path, stat) => (Path.fromOs(path), stat) }

  /** Streams the direct children of a folder without accumulating them. */
  def walkStream[T](
      path: Path^,
      skip: Path^ => Boolean = _ => false,
      preOrder: Boolean = true,
      followLinks: Boolean = false,
      maxDepth: Int = Int.MaxValue,
      includeTarget: Boolean = false
  )(body: os.Generator[Path^{path}]^ => T): T =
    body(
      os.walk.stream(
        path.underlying,
        skip = p => skip(Path.fromOs(p)),
        preOrder = preOrder,
        followLinks = followLinks,
        maxDepth = maxDepth,
        includeTarget = includeTarget
      ).map(Path.fromOs)
    )

  /** Streams folder traversal results together with filesystem metadata. */
  def walkStreamAttrs[T](
      path: Path^,
      skip: (Path^, os.StatInfo) => Boolean = (_, _) => false,
      preOrder: Boolean = true,
      followLinks: Boolean = false,
      maxDepth: Int = Int.MaxValue,
      includeTarget: Boolean = false
  )(body: os.Generator[(Path^{path}, os.StatInfo)]^ => T): T =
    body(
      os.walk.stream.attrs(
        path.underlying,
        skip = (p, stat) => skip(Path.fromOs(p), stat),
        preOrder = preOrder,
        followLinks = followLinks,
        maxDepth = maxDepth,
        includeTarget = includeTarget
      ).map { (path, stat) => (Path.fromOs(path), stat) }
    )

  // =======================================================================
  // Source / Stream Operations
  // =======================================================================

  /**
   * Safely opens an InputStream for reading. 
   * The stream is only valid inside the `body` and is guaranteed to close.
   */
  def withInputStream[T](path: ReadOnlyPath^)(body: InputStream^ => T): T =
    val stream = os.read.inputStream(path.underlying)
    try
      body(stream)
    finally
      stream.close()

  /**
   * Safely opens an OutputStream for writing.
   */
  def withOutputStream[T](path: Path^, createFolders: Boolean = false)(body: OutputStream^ => T): T =
    val stream = os.write.outputStream(path.underlying, createFolders = createFolders)
    try
      body(stream)
    finally
      stream.close()

  /**
   * Safely iterates over lines of a file without loading the whole file into memory.
   * Maps to OS-Lib's os.read.lines.stream
   */
  def withLineStream[T](path: ReadOnlyPath^)(body: os.Generator[String]^ => T): T =
    readLines(path)(body)

  // =======================================================================
  // Metadata & Query Operations
  // =======================================================================

  /**
   * Reads the basic filesystem metadata for the given file.
   * By default, follows symbolic links to read the metadata of whatever the link is pointing at.
   */
  def stat(path: ReadOnlyPath^, followLinks: Boolean = true): os.StatInfo =
    os.stat(path.underlying, followLinks = followLinks)

  /**
   * Reads the POSIX filesystem metadata for the given file,
   * providing information on permissions and ownership.
   * By default, follows symbolic links.
   */
  def statPosix(path: ReadOnlyPath^, followLinks: Boolean = true): os.PosixStatInfo =
    os.stat.posix(path.underlying, followLinks = followLinks)

  /**
   * Returns true if the given path is a file.
   * Follows symbolic links by default.
   */
  def isFile(path: ReadOnlyPath^, followLinks: Boolean = true): Boolean =
    os.isFile(path.underlying, followLinks = followLinks)

  /**
   * Returns true if the given path is a folder.
   * Follows symbolic links by default.
   */
  def isDir(path: ReadOnlyPath^, followLinks: Boolean = true): Boolean =
    os.isDir(path.underlying, followLinks = followLinks)

  /**
   * Returns true if the given path is a symbolic link.
   */
  def isLink(path: ReadOnlyPath^): Boolean =
    os.isLink(path.underlying)

  /**
   * Returns true if the given path is readable.
   */
  def isReadable(path: ReadOnlyPath^): Boolean =
    os.isReadable(path.underlying)

  /**
   * Returns true if the given path is writable.
   */
  def isWritable(path: ReadOnlyPath^): Boolean =
    os.isWritable(path.underlying)

  /**
   * Returns true if the given path is executable.
   */
  def isExecutable(path: ReadOnlyPath^): Boolean =
    os.isExecutable(path.underlying)

  /**
   * Returns the size of the given file, in bytes.
   */
  def size(path: ReadOnlyPath^): Long =
    os.size(path.underlying)

  /**
   * Gets the last-modified timestamp of the given file, in milliseconds.
   */
  def mtime(path: ReadOnlyPath^, followLinks: Boolean = true): Long =
    os.mtime(path.underlying, followLinks = followLinks)

  /**
   * Sets the last-modified timestamp of the given file, in milliseconds.
   */
  def setMtime(path: Path^, millis: Long): Unit =
    os.mtime.set(path.underlying, millis)

  /**
   * Checks if a file or folder exists at the specified path.
   */
  def exists(path: ReadOnlyPath^, followLinks: Boolean = true): Boolean =
    os.exists(path.underlying, followLinks = followLinks)

  // =======================================================================
  // Move Operations
  // =======================================================================

  /**
   * Moves a file or folder from one path to another.   */
  def move(from: Path^, to: Path^, createFolders: Boolean = false, replaceExisting: Boolean = false): Unit =
    os.move(from.underlying, to.underlying, createFolders = createFolders, replaceExisting = replaceExisting)

  /**
   * Moves a file or folder into a destination folder.
   */
  def moveInto(from: Path^, to: Path^): Unit =
    os.move.into(from.underlying, to.underlying)

  /**
   * Moves a file or folder from one path to another.
   */
  def moveOver(from: Path^, to: Path^): Unit =
    os.move.over(from.underlying, to.underlying)

  // =======================================================================
  // Copy Operations
  // =======================================================================

  /**
   * Copies a file or folder from one path to another.
   */
  def copy(from: ReadOnlyPath^, to: Path^): Unit =
    os.copy(from.underlying, to.underlying)

  /**
   * Copies a file or folder from one path to another.
   */
  def copy(from: ReadOnlyPath^, to: Path^, createFolders: Boolean): Unit =
    os.copy(from.underlying, to.underlying, createFolders = createFolders)

  /**
   * Copies a file or folder from one path to another.
   */
  def copy(from: ReadOnlyPath^, to: Path^, mergeFolders: Boolean, createFolders: Boolean): Unit =
    os.copy(from.underlying, to.underlying, mergeFolders = mergeFolders, createFolders = createFolders)

  /**
   * Copies a file or folder into a destination folder.
   */
  def copyInto(from: ReadOnlyPath^, to: Path^): Unit =
    os.copy.into(from.underlying, to.underlying)

  /**
   * Copies a file or folder from one path to another.
   */
  def copyOver(from: ReadOnlyPath^, to: Path^, createFolders: Boolean = false): Unit =
    os.copy.over(from.underlying, to.underlying, createFolders = createFolders)

  // =======================================================================
  // Directory Creation
  // =======================================================================

  /**
   * Creates a single directory at the specified path.
   */
  def makeDir(path: Path^): Unit =
    os.makeDir(path.underlying)

  /**
   * Creates a single directory at the specified path with specified permissions.
   */
  def makeDir(path: Path^, perms: os.PermSet): Unit =
    os.makeDir(path.underlying, perms = perms)

  /**
   * Creates a directory and any necessary enclosing directories.
   */
  def makeDirAll(path: Path^): Unit =
    os.makeDir.all(path.underlying)

  /**
   * Creates a directory and any necessary enclosing directories with specified permissions.
   */
  def makeDirAll(path: Path^, perms: os.PermSet, acceptLinkedDirectory: Boolean): Unit =
    os.makeDir.all(path.underlying, perms = perms, acceptLinkedDirectory = acceptLinkedDirectory)

  // =======================================================================
  // Deletion Operations
  // =======================================================================

  /**
   * Removes a file or empty folder.
   * Returns true if the file was present before removal.
   */
  def remove(target: Path^): Boolean =
    os.remove(target.underlying)

  /**
   * Removes a file or empty folder.
   * If checkExists is true, raises an error if the file does not exist.
   * Returns true if the file was present before removal.
   */
  def remove(target: Path^, checkExists: Boolean): Boolean =
    os.remove(target.underlying, checkExists = checkExists)

  /**
   * Recursively removes a file or folder tree.
   * If ignoreErrors is true, continues removing other files even if some fail.
   */
  def removeAll(target: Path^, ignoreErrors: Boolean = false): Unit =
    os.remove.all(target.underlying, ignoreErrors = ignoreErrors)

  // =======================================================================
  // Symbolic Links & Hard Links
  // =======================================================================

  /**
   * Creates a hard link to the source path from the destination path.
   */
  def hardlink(src: ReadOnlyPath^, dest: Path^): Unit =
    os.hardlink(src.underlying, dest.underlying)

  /**
   * Creates a symbolic link to the source path from the destination path.
   */
  def symlink(link: Path^, dest: Path^): Unit =
    os.symlink(link.underlying, dest.underlying)

  /**
   * Creates a symbolic link with specified permissions.
   */
  def symlink(link: Path^, dest: Path^, perms: os.PermSet): Unit =
    os.symlink(link.underlying, dest.underlying, perms = perms)

  /**
   * Returns the immediate destination of a symbolic link.
   */
  def readLink(src: ReadOnlyPath^): os.FilePath =
    os.readLink(src.underlying)

  /**
   * Returns the absolute destination of a symbolic link.
   */
  def readLinkAbsolute(src: ReadOnlyPath^): Path =
    Path.fromOs(os.readLink.absolute(src.underlying))

  /**
   * Recursively dereferences symbolic links in the given path
   * and returns the canonical path. Returns None if any link is broken.
   */
  def followLink(src: ReadOnlyPath^): Option[Path] =
    os.followLink(src.underlying).map(Path.fromOs)

  /**
   * Follow symbolic links for src and return the resolved path only if it
   * remains inside the provided boundary directory.
   */
  def followLinkWithin(src: ReadOnlyPath^, boundary: Path^): Option[Path^{boundary}] =
    import java.nio.file.Paths
    def isWithin(boundaryOs: os.Path, childOs: os.Path): Boolean =
      try
        val b = Paths.get(boundaryOs.toString).normalize()
        val c = Paths.get(childOs.toString).normalize()
        c.startsWith(b)
      catch
        case _: Throwable => false

    os.followLink(src.underlying).flatMap { resolved =>
      if isWithin(boundary.underlying, resolved) then Some(Path.fromOs(resolved))
      else None
    }

  // =======================================================================
  // Temporary Files & Directories
  // =======================================================================

  /**
   * Creates a temporary file.
   * By default, the file is deleted on JVM exit.
   */
  def temp(
      contents: os.Source = null,
      dir: Path^ = null,
      prefix: String = null,
      suffix: String = null,
      deleteOnExit: Boolean = false,
      perms: os.PermSet = null
  ): Path =
    Path.fromOs(os.temp(
      contents = contents,
      dir = if dir == null then null else dir.underlying,
      prefix = prefix,
      suffix = suffix,
      deleteOnExit = deleteOnExit,
      perms = perms
    ))

  /**
   * Creates a temp file, passes it to body, and removes it when body completes.
   */
  def withTemp[T](
      contents: os.Source = null,
      dir: Path^ = null,
      prefix: String = null,
      suffix: String = null,
      perms: os.PermSet = null
  )(body: Path^ => T): T =
    val p = temp(contents = contents, dir = dir, prefix = prefix, suffix = suffix, deleteOnExit = false, perms = perms)
    try body(p)
    finally
      try os.remove(p.underlying) catch case _: Throwable => ()

  /**
   * Creates a temporary directory.
   */
  def tempDir(
      dir: Path^ = null,
      prefix: String = null,
      deleteOnExit: Boolean = false,
      perms: os.PermSet = null
  ): Path =
    Path.fromOs(os.temp.dir(
      dir = if dir == null then null else dir.underlying,
      prefix = prefix,
      deleteOnExit = deleteOnExit,
      perms = perms
    ))

  /**
   * Creates a temp directory, passes it to body, and recursively removes it when body completes.
   */
  def withTempDir[T](
      dir: Path^ = null,
      prefix: String = null,
      perms: os.PermSet = null
  )(body: Path^ => T): T =
    val d = tempDir(dir = dir, prefix = prefix, deleteOnExit = false, perms = perms)
    try body(d)
    finally
      try os.remove.all(d.underlying) catch case _: Throwable => ()

  // =======================================================================
  // Zip & Unzip Operations
  // =======================================================================

  /**
   * Creates a new zip archive or appends to an existing one.
   * 
   * Sources must be provided as SafeZipSource values, which track the ReadOnlyPath capabilities required:
   * - PathZipSource: requires ReadOnlyPath^ to read from file/folder
   * - PathWithDestZipSource: requires ReadOnlyPath^ with custom zip destination
   * 
   * Returns the destination Path.
   */
  def zip[S^](
      dest: Path^,
      sources: Seq[SafeZipSource^{S}] = List(),
      excludePatterns: Seq[scala.util.matching.Regex] = List(),
      includePatterns: Seq[scala.util.matching.Regex] = List(),
      preserveMtimes: Boolean = false,
      deletePatterns: Seq[scala.util.matching.Regex] = List(),
      compressionLevel: Int = -1,
      followLinks: Boolean = true
  ): Unit =
    // Helper to process one source at a time
    def processSource(src: SafeZipSource^{S}): os.zip.ZipSource =
      src match
        case PathZipSource(p) =>
          if p.underlying.toString.contains("..")
          then throw SafeOsError.ZipTraversalError(p.underlying.toString)
          else p.underlying.asInstanceOf[os.zip.ZipSource]
        case PathWithDestZipSource(p, d) =>
          if p.underlying.toString.contains("..")
          then throw SafeOsError.ZipTraversalError(p.underlying.toString)
          else (p.underlying, d.underlying).asInstanceOf[os.zip.ZipSource]
    
    // Converts SafeZipSource to os.zip.ZipSource and validates during conversion
    val osZipSources = sources.map(processSource(_))
    
    os.zip(
      dest = dest.underlying,
      sources = osZipSources,
      excludePatterns = excludePatterns,
      includePatterns = includePatterns,
      preserveMtimes = preserveMtimes,
      deletePatterns = deletePatterns,
      compressionLevel = compressionLevel,
      followLinks = followLinks
    )

  /**
   * Writes a zip archive to an OutputStream.
   * 
   * Works the same as zip(), but writes the result to a stream instead of a file.
   */
  def zipStream[T, S^](
      sources: Seq[SafeZipSource^{S}] = List(),
      excludePatterns: Seq[scala.util.matching.Regex] = List(),
      includePatterns: Seq[scala.util.matching.Regex] = List(),
      preserveMtimes: Boolean = false,
      compressionLevel: Int = -1,
      followLinks: Boolean = true
  )(body: geny.Writable^ => T): T =
    // Helper to process one source at a time
    def processSource(src: SafeZipSource^{S}): os.zip.ZipSource =
      src match
        case PathZipSource(p) =>
          if p.underlying.toString.contains("..")
          then throw SafeOsError.ZipTraversalError(p.underlying.toString)
          else p.underlying.asInstanceOf[os.zip.ZipSource]
        case PathWithDestZipSource(p, d) =>
          if p.underlying.toString.contains("..")
          then throw SafeOsError.ZipTraversalError(p.underlying.toString)
          else (p.underlying, d.underlying).asInstanceOf[os.zip.ZipSource]
    
    // Converts SafeZipSource to os.zip.ZipSource and validates during conversion
    val osZipSources = sources.map(processSource(_))
    
    body(os.zip.stream(
      sources = osZipSources,
      excludePatterns = excludePatterns,
      includePatterns = includePatterns,
      preserveMtimes = preserveMtimes,
      compressionLevel = compressionLevel,
      followLinks = followLinks
    ))

  /**
   * Extracts a zip archive to a destination folder.
   */
  def unzip(
      source: ReadOnlyPath^,
      dest: Path^,
      excludePatterns: Seq[scala.util.matching.Regex] = List()
  ): Unit =
    // Validate that zip entries don't escape the destination
    val entries = os.unzip.list(source.underlying)
    for entry <- entries do
      if entry.toString.contains("..") then
        throw SafeOsError.UnzipEscapeError(entry.toString, dest.underlying.toString)
    
    os.unzip(
      source = source.underlying,
      dest = dest.underlying,
      excludePatterns = excludePatterns
    )

  /**
   * Lists the contents of a zip archive without extracting.
   */
  def unzipList(source: ReadOnlyPath^): geny.Generator[os.SubPath] =
    os.unzip.list(source.underlying)

  /**
   * Extracts a zip archive from an InputStream.
   */
  def unzipStream[T](
      source: InputStream^,
      dest: Path^,
      excludePatterns: Seq[scala.util.matching.Regex] = List()
  ): Unit =
    // Note: We cannot validate stream entries before extraction without reading the stream.
    // This function relies on os.unzip.stream to fail if entries escape.
    os.unzip.stream(
      source = source,
      dest = dest.underlying,
      excludePatterns = excludePatterns
    )

  // =======================================================================
  // Subprocess Operations
  // =======================================================================

  /**
   * Runs a command and returns the result after the subprocess has finished.
   *
   * The executable is a tracked path, and path-like arguments must also carry
   * capabilities so callers cannot hide filesystem references in subprocess
   * construction.
   */
  def call(
      command: SafeCommand^,
      cwd: Path^ = null,
      env: Map[String, String] = null,
      stdin: os.ProcessInput = os.Pipe,
      stdout: os.ProcessOutput = os.Pipe,
      stderr: os.ProcessOutput = os.Inherit,
      mergeErrIntoOut: Boolean = false,
      timeout: Long = Long.MaxValue,
      check: Boolean = true,
      propagateEnv: Boolean = true,
      shutdownGracePeriod: Long = 100,
      destroyOnExit: Boolean = true
  ): os.CommandResult =
    os.call(
      cmd = command.toOsShellable,
      cwd = if cwd == null then null else cwd.underlying,
      env = env,
      stdin = stdin,
      stdout = stdout,
      stderr = stderr,
      mergeErrIntoOut = mergeErrIntoOut,
      timeout = timeout,
      check = check,
      propagateEnv = propagateEnv,
      shutdownGracePeriod = shutdownGracePeriod,
      destroyOnExit = destroyOnExit
    )

  /**
   * Loans a running subprocess to the provided body.
   *
   * The subprocess handle is valid only inside `body`. When the body returns,
   * the process is destroyed if it is still alive.
   */
  def withProcess[T](
      command: SafeCommand^,
      cwd: Path^ = null,
      env: Map[String, String] = null,
      stdin: os.ProcessInput = os.Pipe,
      stdout: os.ProcessOutput = os.Pipe,
      stderr: os.ProcessOutput = os.Inherit,
      mergeErrIntoOut: Boolean = false,
      shutdownGracePeriod: Long = 100
  )(body: RunningProcess^ => T): T =
    val process = new RunningProcess(os.spawn(
      cmd = command.toOsShellable,
      cwd = if cwd == null then null else cwd.underlying,
      env = env,
      stdin = stdin,
      stdout = stdout,
      stderr = stderr,
      mergeErrIntoOut = mergeErrIntoOut,
      shutdownGracePeriod = shutdownGracePeriod,
      destroyOnExit = false
    ))

    try body(process)
    finally
      if process.isAlive() then process.destroy()
