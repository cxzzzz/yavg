package yavg.test.cases

/** Kernel test cases */
object KernelCases {

  def all: List[TestCase] = List(
    TestCase(
      name = "transpose",
      description = "Transpose kernel",
      program = Program.fromBinary("src/test/c/kernel/transpose/transpose.bin")
    ),
    TestCase(
      name = "vectorAdd",
      description = "Vector addition kernel",
      program = Program.fromBinary("src/test/c/kernel/vector_add/vector_add.bin")
    ),
    TestCase(
      name = "sharedMemReduction",
      description = "Shared memory reduction kernel",
      program = Program.fromBinary("src/test/c/kernel/shared_memory_reduction/shared_memory_reduction.bin")
    ),
    TestCase(
      name = "divergentControlFlow",
      description = "Divergent loops, nested if-else, break/continue, and nested divergent loops kernel",
      program = Program.fromBinary("src/test/c/kernel/divergent_control_flow/divergent_control_flow.bin")
    )
  )

  def find(name: String): Option[TestCase] = all.find(_.name == name)
}
