package java.nio.channels

import java.io.{FileDescriptor, IOException}
import java.util.{ArrayList, HashMap}

import scala.scalanative.meta.LinktimeInfo.isWindows
import scala.scalanative.posix.sys.stat
import scala.scalanative.posix.sys.statOps._
import scala.scalanative.unsafe._
import scala.scalanative.unsigned._
import scala.scalanative.windows.FileApi._
import scala.scalanative.windows.FileApiOps._

/* Java holds file locks on behalf of the whole virtual machine: a request
 * overlapping a lock this process already holds must be refused with an
 * OverlappingFileLockException, whichever thread and whichever channel it
 * comes from.
 *
 * The operating system does not help with that. POSIX record locks are owned
 * by the process, so fcntl() grants the second request instead of refusing it,
 * and on Windows a lock is owned by the handle, so a second handle on the same
 * file is a different owner. This table is the missing registry.
 *
 * Locks are indexed by the identity of the file itself - device and inode on
 * Unix, volume serial number and file index on Windows - rather than by the
 * path used to open it, so that two channels opened on the same file are seen
 * to conflict even when they name it differently.
 */
private[java] object FileLockTable {

  /** Identity of an open file, as the operating system sees it. */
  final class Key private[FileLockTable] (
      private[FileLockTable] val high: Long,
      private[FileLockTable] val low: Long
  ) {
    override def hashCode(): Int =
      java.lang.Long.hashCode(high) * 31 + java.lang.Long.hashCode(low)

    override def equals(other: Any): Boolean = other match {
      case that: Key => (high == that.high) && (low == that.low)
      case _         => false
    }
  }

  // guarded by itself
  private val locks = new HashMap[Key, ArrayList[FileLockImpl]]()

  def keyOf(fd: FileDescriptor): Key = {
    if (isWindows) {
      val info = stackalloc[ByHandleFileInformation]()
      if (!GetFileInformationByHandle(fd.handle, info))
        throw new IOException("Could not identify file to lock")
      new Key(info.volumeSerialNumber.toLong, info.fileIndex.toLong)
    } else
      Zone.acquire { implicit z =>
        // statbuf is too large to be thread stack friendly.
        val statBuf = alloc[stat.stat]()
        if (stat.fstat(fd.fd, statBuf) != 0)
          throw new IOException("Could not identify file to lock")
        new Key(statBuf.st_dev.toLong, statBuf.st_ino.toLong)
      }
  }

  /** Records a lock which is about to be acquired.
   *
   *  Called before the operating system request, not after, so that a thread
   *  blocked in a blocking lock() is already visible to a concurrent request
   *  for an overlapping region, as FileChannel#tryLock describes.
   *
   *  @throws OverlappingFileLockException
   *    if this process already holds, or is in the course of acquiring, a lock
   *    overlapping the region of `lock`.
   */
  def add(lock: FileLockImpl): Unit = locks.synchronized {
    val key = lock.fileKey
    val held = locks.get(key)

    if (held == null) {
      val added = new ArrayList[FileLockImpl]()
      added.add(lock)
      locks.put(key, added)
    } else {
      var i = 0
      while (i < held.size()) {
        val existing = held.get(i)
        // released, or invalidated by its channel being closed
        if (!existing.isValid()) held.remove(i)
        else {
          if (existing.overlaps(lock.position, lock.size))
            throw new OverlappingFileLockException()
          i += 1
        }
      }
      held.add(lock)
    }
  }

  def remove(lock: FileLockImpl): Unit = locks.synchronized {
    val key = lock.fileKey
    val held = locks.get(key)
    if (held != null) {
      held.remove(lock)
      if (held.isEmpty()) locks.remove(key)
    }
  }
}
