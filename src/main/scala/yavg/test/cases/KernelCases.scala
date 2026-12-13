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
    ),
    TestCase(
      name = "gemm",
      description = "Tiled 16x16 int32 GEMM kernel",
      program = Program.fromBinary("src/test/c/kernel/gemm/gemm.bin")
    ),
    TestCase(
      name = "conv2d",
      description = "3x3 2D convolution with shared-memory halo tiling kernel",
      program = Program.fromBinary("src/test/c/kernel/conv2d/conv2d.bin")
    ),
    TestCase(
      name = "spmv",
      description = "CSR sparse matrix-vector multiplication kernel",
      program = Program.fromBinary("src/test/c/kernel/spmv/spmv.bin")
    ),
    TestCase(
      name = "mandelbrot",
      description = "Fixed-point Q11 Mandelbrot escape-time kernel",
      program = Program.fromBinary("src/test/c/kernel/mandelbrot/mandelbrot.bin")
    ),
    TestCase(
      name = "scan",
      description = "Blelloch exclusive parallel prefix sum kernel",
      program = Program.fromBinary("src/test/c/kernel/scan/scan.bin")
    ),
    TestCase(
      name = "bitonicSort",
      description = "Shared-memory bitonic sorting network kernel",
      program = Program.fromBinary("src/test/c/kernel/bitonic_sort/bitonic_sort.bin")
    )
  )

  def find(name: String): Option[TestCase] = all.find(_.name == name)
}
