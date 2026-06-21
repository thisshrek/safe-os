package safe_os

import language.experimental.captureChecking

/** The root of all SafeOS-specific failures. */
sealed class SafeOsError(val message: String, val diagnostic: String) extends Exception(message)

object SafeOsError:
  /** Traversal Violations */
  class PathEscapementError(attempted: String) extends SafeOsError(
    s"Security Violation: Path traversal attempted via '$attempted'.",
    "SafeOS prevents '..' segments to ensure a capability cannot escape its root."
  )

  /** Symlink Escape Violations */
  class SymlinkEscapeError(link: String, target: String) extends SafeOsError(
    s"Security Violation: Symlink '$link' escapes safe boundary by pointing to '$target'.",
    "Symlinks must not point outside the safe filesystem boundary to prevent capability leakage."
  )

  /** Unzip Escape Violations */
  class UnzipEscapeError(entryPath: String, destination: String) extends SafeOsError(
    s"Security Violation: Zip entry '$entryPath' would escape destination '$destination'.",
    "Zip extraction must not create files outside the specified destination directory."
  )

  /** Zip Traversal Violations */
  class ZipTraversalError(path: String) extends SafeOsError(
    s"Security Violation: Zip source '$path' contains path traversal sequences.",
    "Zip sources must not contain '..' segments or absolute paths that could escape the archive."
  )

  /** Permission Violations */
  class InsufficientCapabilityError(required: String, provided: String) extends SafeOsError(
    s"Capability Mismatch: Required $required access, but only $provided was available.",
    "Use a 'Path' capability for writing/modifying; 'ReadOnlyPath' is restricted to metadata and reading."
  )

  /** Capture/Scope Violations */
  class CaptureScopeError(resource: String) extends SafeOsError(
    s"Capture Violation: Accessing $resource outside of its valid lifetime.",
    "This resource was 'loaned' in a body block. Capture Checking (-Ycc) prevents it from being used after the block closes."
  )

  /** Process Lifetime Violations */
  class ProcessDiedError() extends SafeOsError(
    "Capture Violation: Accessing a subprocess after it has exited.",
    "Subprocess handles are loaned resources; interact with them only while the process is alive."
  )

  /** Standard OS Errors */
  class SystemIoError(underlying: Throwable) extends SafeOsError(
    s"OS Error: ${underlying.getMessage}",
    "The underlying filesystem reported a physical error (e.g., File Not Found or Disk Full)."
  )
