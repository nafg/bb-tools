package reviewcore

import scala.util.hashing.MurmurHash3

object Hash:
  /** 128 bits in hex. It tells contents apart, and is no protection against someone looking for a collision. */
  def of(text: String): String =
    val bytes = text.getBytes("UTF-8")
    List(0, 1, 2, 3).map(seed => f"${MurmurHash3.bytesHash(bytes, seed)}%08x").mkString
