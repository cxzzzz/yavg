package yavg.test.cases

import java.io.File
import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters._
import scala.sys.process.{Process, ProcessLogger}

object KernelCases {
  private val kernelRoot: Path = Paths.get("src/test/c/kernel")

  private def snakeToCamel(s: String): String =
    s.split('_').zipWithIndex.map { case (p, i) => if (i == 0) p else p.capitalize }.mkString

  private def hasKernelSources(dir: Path): Boolean = {
    val stream = Files.list(dir)
    try {
      stream.iterator().asScala.exists { p =>
        val name = p.getFileName.toString
        Files.isRegularFile(p) && (name.endsWith(".cpp") || name.endsWith(".S"))
      }
    } finally {
      stream.close()
    }
  }

  private def buildAndLoad(workDir: File, dirName: String): Program = synchronized {
    val absWork = workDir.getAbsoluteFile
    val cmd = Seq("make", "-j4", s"WORK_DIR=${absWork.getPath}", s"build-kernel-$dirName")
    val out = new StringBuilder
    val code = Process(cmd).!(ProcessLogger(l => out.append(l).append('\n')))
    if (code != 0) {
      throw new RuntimeException(s"Command failed (exit $code): ${cmd.mkString(" ")}\n$out")
    }
    Program.fromBinary(new File(absWork, s"kernels/$dirName/$dirName.bin").getPath)
  }

  lazy val all: List[TestCase] = {
    val stream = Files.list(kernelRoot)
    val dirs =
      try {
        stream
          .iterator()
          .asScala
          .filter(p => Files.isDirectory(p) && hasKernelSources(p))
          .map(_.getFileName.toString)
          .toList
          .sorted
      } finally {
        stream.close()
      }
    require(dirs.nonEmpty, s"No C/C++ kernel directories found under $kernelRoot")
    dirs.map { dirName =>
      val name = snakeToCamel(dirName)
      TestCase.fromWorkspace(name = name, description = s"C/C++ kernel '$dirName'") { workDir =>
        buildAndLoad(workDir, dirName)
      }
    }
  }

  def find(name: String): Option[TestCase] = all.find(_.name == name)
}
