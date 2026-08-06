package java.nio.channels

import java.io.{FileDescriptor, IOException}

import scala.scalanative.libc.stdio
import scala.scalanative.meta.LinktimeInfo.isWindows
import scala.scalanative.posix.fcntl._
import scala.scalanative.posix.fcntlOps._
import scala.scalanative.unsigned._
import scala.scalanative.windows.FileApi
import scalanative.unsafe._

/* The operating system lock underneath is owned by the process (fcntl record
 * locks) or by the handle (LockFileEx), where Java specifies a lock held on
 * behalf of the entire virtual machine. FileLockTable makes up the difference,
 * refusing a request which overlaps one this process already holds; `fileKey`
 * is this lock's entry in that table.
 */
private[java] final class FileLockImpl(
    channel: FileChannel,
    position: Long,
    size: Long,
    shared: Boolean,
    fd: FileDescriptor,
    private[channels] val fileKey: FileLockTable.Key
) extends FileLock(channel, position, size, shared) {
  var released: Boolean = false

  override def isValid(): Boolean =
    !released && channel.isOpen()

  override def release(): Unit = {
    if (!channel.isOpen()) throw new ClosedChannelException()
    if (isWindows) {
      if (!FileApi.UnlockFile(
            fd.handle,
            position.toInt.toUInt,
            (position >> 32).toInt.toUInt,
            size.toInt.toUInt,
            (size >> 32).toInt.toUInt
          ))
        throw new IOException()
    } else {
      val fl = stackalloc[flock]()
      fl.l_start = position.toSize
      fl.l_len = size.toSize
      fl.l_pid = 0
      fl.l_type = F_UNLCK
      fl.l_whence = stdio.SEEK_SET
      if (fcntl(fd.fd, F_SETLK, fl) != 0)
        throw new IOException()
    }
    released = true
    FileLockTable.remove(this)
  }
}
