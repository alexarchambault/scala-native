package org.scalanative.testsuite.javalib.nio.channels

// Ported from Apache Harmony

import java.io.{File, RandomAccessFile}
import java.nio.channels.{FileChannel, FileLock, OverlappingFileLockException}
import java.util.concurrent.atomic.AtomicReference

import org.junit.Assert._
import org.junit.Assume._
import org.junit.{After, Before, Test}

import org.scalanative.testsuite.utils.AssertThrows.assertThrows
import org.scalanative.testsuite.utils.Platform.{
  executingInJVM, executingInJVMOnJDK8OrLower
}

import scala.scalanative.junit.utils.AssumesHelper._

class FileLockTest {

  private var tempFile: File = null
  private var readWriteChannel: FileChannel = null
  private var mockLock: MockFileLock = null

  class MockFileLock(
      channel: FileChannel,
      position: Long,
      size: Long,
      shared: Boolean
  ) extends FileLock(channel, position, size, shared) {

    private var valid = true

    def isValid(): Boolean =
      valid

    def release() =
      valid = false
  }

  @Before def setUp(): Unit = {
    tempFile = File.createTempFile("testing", "tmp")
    tempFile.deleteOnExit()
    val randomAccessFile = new RandomAccessFile(tempFile, "rw")
    readWriteChannel = randomAccessFile.getChannel()
    mockLock = new MockFileLock(readWriteChannel, 10, 100, false)
  }

  private def openChannel(): FileChannel =
    new RandomAccessFile(tempFile, "rw").getChannel()

  @After def tearDown(): Unit = {
    if (readWriteChannel != null) {
      readWriteChannel.close()
    }
  }

  @Test def testConstructorLjava_nio_channels_FileChannelJJZ(): Unit = {
    if (executingInJVM && executingInJVMOnJDK8OrLower) {
      val fileLock1 = new MockFileLock(null, 0, 0, false)
      assertNull(fileLock1.channel())
    } else {
      assertThrows(
        classOf[NullPointerException],
        new MockFileLock(null, 0, 0, false)
      )
    }

    assertThrows(
      classOf[IllegalArgumentException],
      new MockFileLock(readWriteChannel, -1, 0, false)
    )
    assertThrows(
      classOf[IllegalArgumentException],
      new MockFileLock(readWriteChannel, 0, -1, false)
    )
  }

  @Test def testChannel(): Unit = {
    assertSame(readWriteChannel, mockLock.channel())
    if (executingInJVM && executingInJVMOnJDK8OrLower) {
      val lock = new MockFileLock(null, 0, 10, true)
      assertNull(lock.channel())
    } // not possible on JDK 11+ would require not yet implemented asynchronous channe;
  }

  @Test def testPosition(): Unit = {
    val fileLock1 = new MockFileLock(readWriteChannel, 20, 100, true)
    assertEquals(20, fileLock1.position())

    val position = Integer.MAX_VALUE.toLong + 1
    val fileLock2 = new MockFileLock(readWriteChannel, position, 100, true)
    assertEquals(position, fileLock2.position())
  }

  @Test def testSize(): Unit = {
    val fileLock1 = new MockFileLock(readWriteChannel, 20, 100, true)
    assertEquals(100, fileLock1.size())

    val position = 0x0fffffffffffffffL
    val size = Integer.MAX_VALUE.toLong + 1
    val fileLock2 = new MockFileLock(readWriteChannel, position, size, true)
    assertEquals(size, fileLock2.size())
  }

  @Test def testIsShared(): Unit = {
    assertFalse(mockLock.isShared())
    val lock = new MockFileLock(readWriteChannel, 0, 10, true)
    assertTrue(lock.isShared())
  }

  @Test def testOverlapsJJ(): Unit = {
    assertTrue("mockLock.overlaps(0, 11)", mockLock.overlaps(0, 11))
    assertFalse("mockLock.overlaps(0, 10)", mockLock.overlaps(0, 10))
    assertTrue("mockLock.overlaps(100, 110)", mockLock.overlaps(100, 110))
    assertTrue("mockLock.overlaps(99, 110)", mockLock.overlaps(99, 110))
    assertFalse("mockLock.overlaps(-1, 10)", mockLock.overlaps(-1, 10))
  }

  @Test def testIsValid(): Unit = {
    // locks are not supported because it is unclear how to lock Long.MaxValue
    // on a 32-bit platform (where size is an int)
    assumeNot32Bit()
    val fileLock = readWriteChannel.lock()
    assertTrue(fileLock.isValid())
    fileLock.release()
    assertFalse(fileLock.isValid())
  }

  /* Locks are held on behalf of the whole virtual machine, so an overlapping
   * request has to be refused even though the operating system, which owns
   * its record locks per process, would grant it.
   */

  @Test def overlappingLockOnSameChannel(): Unit = {
    val fileLock = readWriteChannel.lock(0L, 10L, false)
    try {
      assertThrows(
        classOf[OverlappingFileLockException],
        readWriteChannel.tryLock(5L, 10L, false)
      )
      assertThrows(
        classOf[OverlappingFileLockException],
        readWriteChannel.lock(5L, 10L, false)
      )
    } finally fileLock.release()
  }

  @Test def overlappingLockOnAnotherChannelOfSameFile(): Unit = {
    val fileLock = readWriteChannel.lock(0L, 10L, false)
    val otherChannel = openChannel()
    try {
      assertThrows(
        classOf[OverlappingFileLockException],
        otherChannel.tryLock(5L, 10L, false)
      )
    } finally {
      fileLock.release()
      otherChannel.close()
    }
  }

  @Test def overlappingLockFromAnotherThread(): Unit = {
    val fileLock = readWriteChannel.lock(0L, 10L, false)
    try {
      val thrown = new AtomicReference[Throwable](null)
      val thread = new Thread(new Runnable {
        def run(): Unit =
          try readWriteChannel.tryLock(5L, 10L, false)
          catch { case t: Throwable => thrown.set(t) }
      })
      thread.start()
      thread.join()
      assertTrue(
        s"expected an OverlappingFileLockException, got ${thrown.get()}",
        thrown.get().isInstanceOf[OverlappingFileLockException]
      )
    } finally fileLock.release()
  }

  @Test def nonOverlappingLocks(): Unit = {
    val fileLock = readWriteChannel.lock(0L, 10L, false)
    val otherChannel = openChannel()
    try {
      val adjacent = readWriteChannel.tryLock(10L, 10L, false)
      assertNotNull("adjacent region of the same channel", adjacent)
      adjacent.release()

      val fromOther = otherChannel.tryLock(20L, 10L, false)
      assertNotNull("distinct region of another channel", fromOther)
      fromOther.release()
    } finally {
      fileLock.release()
      otherChannel.close()
    }
  }

  @Test def releasedLockNoLongerOverlaps(): Unit = {
    readWriteChannel.lock(0L, 10L, false).release()
    val fileLock = readWriteChannel.tryLock(5L, 10L, false)
    assertNotNull(fileLock)
    fileLock.release()
  }

  @Test def lockOfClosedChannelNoLongerOverlaps(): Unit = {
    val otherChannel = openChannel()
    otherChannel.lock(0L, 10L, false)
    otherChannel.close()

    val fileLock = readWriteChannel.tryLock(5L, 10L, false)
    assertNotNull(fileLock)
    fileLock.release()
  }

}
