cmake_minimum_required(VERSION 3.20)
project(yavg-llvm-pass LANGUAGES C CXX)

find_package(LLVM REQUIRED CONFIG)

message(STATUS "Found LLVM ${LLVM_PACKAGE_VERSION}")
message(STATUS "Using LLVMConfig.cmake in: ${LLVM_DIR}")

separate_arguments(LLVM_DEFINITIONS_LIST NATIVE_COMMAND ${LLVM_DEFINITIONS})

add_library(YavgSimtPass MODULE
  LowerSimtControlFlow.cpp
)

target_include_directories(YavgSimtPass PRIVATE ${LLVM_INCLUDE_DIRS})
target_compile_definitions(YavgSimtPass PRIVATE ${LLVM_DEFINITIONS_LIST})

set_target_properties(YavgSimtPass PROPERTIES
  PREFIX ""
  OUTPUT_NAME "LLVMYAVG"
  CXX_STANDARD 17
  CXX_STANDARD_REQUIRED ON
  CXX_EXTENSIONS OFF
)

if (NOT LLVM_ENABLE_RTTI)
  target_compile_options(YavgSimtPass PRIVATE -fno-rtti)
endif()

if (APPLE)
  target_link_options(YavgSimtPass PRIVATE -undefined dynamic_lookup)
endif()
