//| moduleDeps: [Errors.scala, Path.scala]
package safe_os

import language.experimental.captureChecking

// =======================================================================
// Safe Zip Source Types
// =======================================================================

/**
 * Sealed trait for zip sources that track capabilities.
 * 
 * Zip sources represent where data comes from when creating a zip archive.
 * The key question: what capabilities are required to access this source?
 * 
 * - PathZipSource: Requires ReadOnlyPath^ capability to read the file
 * - PathWithDestZipSource: Requires ReadOnlyPath^ capability, maps to custom zip destination
 */
sealed trait SafeZipSource

/**
 * A zip source from a file path.
 * The file is added to the zip at its original name (or folder structure if a directory).
 * Carries the ReadOnlyPath capability. The file must be readable.
 */
case class PathZipSource(path: ReadOnlyPath^) extends SafeZipSource

/**
 * A zip source from a file path with a custom destination within the zip.
 * The file/folder is added to the zip at the specified destination path.
 * Carries the ReadOnlyPath capability. The file must be readable.
 */
case class PathWithDestZipSource(path: ReadOnlyPath^, dest: SubPath) extends SafeZipSource

object SafeZipSource:
  /**
   * Create a zip source from a file or folder path.
   * The file's read capability is required and captured.
   */
  def fromPath(path: ReadOnlyPath^): PathZipSource^{path} =
    PathZipSource(path)
  
  /**
   * Create a zip source from a file path with a custom destination in the zip.
   * The file's read capability is required and captured.
   */
  def fromPath(path: ReadOnlyPath^, dest: SubPath): PathWithDestZipSource^{path} =
    PathWithDestZipSource(path, dest)
