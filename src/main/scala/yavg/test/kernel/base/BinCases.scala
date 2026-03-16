package yavg.test.kernel.base

/** 二进制 kernel 测试配置 */
object BinCases {

  def all: List[BinTestCase] = List(
    BinTestCase(
      name = "transpose",
      description = "Transpose kernel",
      binPath = "src/test/c/kernel/transpose/build/transpose.bin",
      loadAddr = 0L,
      timeout = 100_000_000_000L
    ),
    BinTestCase(
      name = "vectorAdd",
      description = "Vector addition kernel",
      binPath = "src/test/c/kernel/vector_add/build/vector_add.bin",
      loadAddr = 0L,
      timeout = 100_000_000_000L
    ),
    BinTestCase(
      name = "sharedMemReduction",
      description = "Shared memory reduction kernel",
      binPath = "src/test/c/kernel/shared_memory_reduction/build/shared_memory_reduction.bin",
      loadAddr = 0L,
      timeout = 8_000_000_000L
    )
  )

  def find(name: String): Option[BinTestCase] = all.find(_.name == name)
}
