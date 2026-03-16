package yavg.test.kernel.base

/** Kernel test cases */
object KernelCases {

  def all: List[TestCase] = List(
    TestCase(
      name = "transpose",
      description = "Transpose kernel",
      program = Program.fromBinary("src/test/c/kernel/transpose/build/transpose.bin")
    ),
    TestCase(
      name = "vectorAdd",
      description = "Vector addition kernel",
      program = Program.fromBinary("src/test/c/kernel/vector_add/build/vector_add.bin")
    ),
    TestCase(
      name = "sharedMemReduction",
      description = "Shared memory reduction kernel",
      program = Program.fromBinary("src/test/c/kernel/shared_memory_reduction/build/shared_memory_reduction.bin")
    )
  )

  def find(name: String): Option[TestCase] = all.find(_.name == name)
}
