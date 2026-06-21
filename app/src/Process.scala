//| moduleDeps: [Errors.scala, Path.scala]
package safe_os

import language.experimental.captureChecking

// =======================================================================
// Safe Subprocess Command Model
// =======================================================================

/**
 * Structured subprocess arguments.
 *
 * Literals are allowed as plain text, while filesystem-derived arguments must
 * keep their capabilities so callers cannot smuggle a path-like value without
 * holding the corresponding path capability.
 */
sealed trait CommandArg:
  private[safe_os] def render: String

object CommandArg:
  def text(value: String): TextArg = TextArg(value)
  def path(value: ReadOnlyPath^): PathArg^ = PathArg(value)
  def subPath(value: SubPath^): SubPathArg^ = SubPathArg(value)

final case class TextArg(value: String) extends CommandArg:
  private[safe_os] def render: String = value

final case class PathArg(value: ReadOnlyPath^) extends CommandArg:
  private[safe_os] def render: String = value.underlying.toString

final case class SubPathArg(value: SubPath^) extends CommandArg:
  private[safe_os] def render: String = value.underlying.toString

/**
 * A subprocess command with a tracked executable path.
 */
sealed trait SafeCommand:
  private[safe_os] def toOsShellable: os.Shellable

/**
 * Direct execution of an executable path with structured arguments.
 */
final case class ShellCommand(program: String, args: Seq[CommandArg] = Vector.empty) extends SafeCommand:
  private[safe_os] def toOsShellable: os.Shellable =
    if args.isEmpty then program
    else program +: args.map(_.render)

object SafeCommand:
  def shell(program: ReadOnlyPath^, args: CommandArg*): ShellCommand^{program} = 
    ShellCommand(program.toString(), args.toVector)


// =======================================================================
// Live Process Handle
// =======================================================================

/**
 * A running subprocess handle that is only valid inside a loaned scope.
 *
 * Accessors defensively check liveness so interactions after the process has
 * exited fail fast instead of silently reading/writing a dead process.
 */
final class RunningProcess private[safe_os] (private val underlying: os.SubProcess):
  private def ensureAlive(): Unit =
    if !underlying.isAlive() then
      throw SafeOsError.ProcessDiedError()

  def isAlive(): Boolean = underlying.isAlive()
  def destroy(): Unit = underlying.destroy()

  def stdin: os.SubProcess.InputStream^{this} =
    ensureAlive()
    underlying.stdin

  def stdout: os.SubProcess.OutputStream^{this} =
    ensureAlive()
    underlying.stdout

  def stderr: os.SubProcess.OutputStream^{this} =
    ensureAlive()
    underlying.stderr
