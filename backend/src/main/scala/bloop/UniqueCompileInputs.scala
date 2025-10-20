package bloop

import bloop.util.CacheHashCode
import bloop.util.HashedSource

import xsbti.compile.FileHash

case class UniqueCompileInputs(
    sources: Vector[HashedSource],
    classpath: Vector[FileHash],
    options: Vector[String],
    scalaJars: Vector[String],
    originProjectPath: String
) extends CacheHashCode {

  /**
   * Custom hash code that does not take into account ordering of `sources`
   * and `classpath` hashes that can change from run to run since they are
   * computed in parallel. This hash code is cached in a val so that we don't
   * need to recompute it every time we use it in a map/set.
   */
  override lazy val hashCode: Int = {
    import scala.util.hashing.MurmurHash3
    val sourcesHashCode = MurmurHash3.unorderedHash(sources, 0)
    val classpathHashCode = MurmurHash3.unorderedHash(classpath, sourcesHashCode)
    val optionsHashCode = MurmurHash3.unorderedHash(options, classpathHashCode)
    val scalaJarsHashCode = MurmurHash3.unorderedHash(scalaJars, optionsHashCode)
    MurmurHash3.stringHash(originProjectPath, scalaJarsHashCode)
  }

  private def realEquals(that: UniqueCompileInputs): Boolean = {
    sources.toSet == that.sources.toSet &&
    classpath.toSet == that.classpath.toSet &&
    options.toSet == that.options.toSet &&
    scalaJars.toSet == that.scalaJars.toSet &&
    originProjectPath == that.originProjectPath
  }

  override def equals(other: Any): Boolean = {
    other match {
      case other: UniqueCompileInputs =>
        val used = this.hashCode == other.hashCode
        val real = realEquals(other)
        if (used != real) {
          val msg = s"Equality issue! used = $used, real = $real\n${"-"*20}\n$this\n${"-"*20}\n$other\n${"-"*20}"
          System.err.println(msg)
          throw new Exception(msg)
        }
        used
      case _ => false
    }
  }
}

object UniqueCompileInputs {

  def emptyFor(originPath: String): UniqueCompileInputs = {
    UniqueCompileInputs(Vector.empty, Vector.empty, Vector.empty, Vector.empty, originPath)
  }
}
