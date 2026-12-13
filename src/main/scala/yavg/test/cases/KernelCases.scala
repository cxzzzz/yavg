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
      name = "sharedMemoryReduction",
      description = "Shared memory reduction kernel",
      program = Program.fromBinary("src/test/c/kernel/shared_memory_reduction/shared_memory_reduction.bin")
    ),
    TestCase(
      name = "divergentControlFlow",
      description = "Divergent loops, nested if-else, break/continue, and nested divergent loops kernel",
      program = Program.fromBinary("src/test/c/kernel/divergent_control_flow/divergent_control_flow.bin")
    ),
    TestCase(
      name = "cppFeatures",
      description = "C++ global ctors, templates, device methods, RAII, and multi-launch kernel",
      program = Program.fromBinary("src/test/c/kernel/cpp_features/cpp_features.bin")
    )
  )

  def find(name: String): Option[TestCase] = all.find(_.name == name)
}
