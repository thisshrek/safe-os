//| moduleDeps: [Errors.scala]
package safe_os

import language.experimental.captureChecking

// --- Pure Data (Not Capabilities) ---

class RelPath(private[safe_os] val underlying: os.RelPath):
  def asSubPath: SubPath =
    try new SubPath(underlying.asSubPath)
    catch case _ => throw SafeOsError.PathEscapementError(underlying.toString)

class SubPath(private[safe_os] val underlying: os.SubPath):
  def /(sub: SubPath^): SubPath^{this, sub} = new SubPath(underlying / sub.underlying)
  override def toString: String = underlying.toString

// --- Capabilities Tracked by Capture Checking ---

/**
 * A capability that only allows reading operations.
 */
sealed trait ReadOnlyPath:
  private[safe_os] val underlying: os.Path
  def /(sub: SubPath^): ReadOnlyPath^{this, sub} = new ReadOnlyPathImpl(underlying / sub.underlying)

  def stat(): os.StatInfo = os.stat(underlying)
  def exists(): Boolean = os.exists(underlying)

private class ReadOnlyPathImpl(val underlying: os.Path) extends ReadOnlyPath

/**
 * Path is a sub-type of ReadOnlyPath, meaning anywhere a ReadOnlyPath is needed,
 * a full Path can be passed, but not vice versa.
 */
class Path private (private[safe_os] override val underlying: os.Path) extends ReadOnlyPath:
  // Appending to a full path yields another full path
  override def /(sub: SubPath^): Path^{this, sub} = new Path(underlying / sub.underlying)
  def last: String = underlying.last
  def subRelativeTo(root: Path^): SubPath^{this, root} = new SubPath(underlying.subRelativeTo(root.underlying))
  override def toString: String = underlying.toString

object Path:
  private[safe_os] def fromOs(path: os.Path): Path = new Path(path)
  
  /** Create a runtime-only ReadOnlyPath (for testing). */
  private[safe_os] def fromOsReadOnly(path: os.Path): ReadOnlyPath = new ReadOnlyPathImpl(path)
