from SCons.Builder import Builder

import os
import glob
import shutil

def Init(env):
    env['ROOT_DIR'] = os.path.abspath(os.path.join(os.path.dirname(__file__), '../../../../'))

    env['TOOLCHAIN_PATH'] = os.environ.get('TOOLCHAIN_PATH', '')
    env['CLANG'] = os.path.join(env['TOOLCHAIN_PATH'], 'clang')
    env['OPT'] = os.path.join(env['TOOLCHAIN_PATH'], 'opt')
    env['LLC'] = os.path.join(env['TOOLCHAIN_PATH'], 'llc')
    env['LLVM_MC'] = os.path.join(env['TOOLCHAIN_PATH'], 'llvm-mc')
    env['LLD'] = os.path.join(env['TOOLCHAIN_PATH'], 'ld.lld')
    env['LLVM_OBJCOPY'] = os.path.join(env['TOOLCHAIN_PATH'], 'llvm-objcopy')
    env['LLVM_OBJDUMP'] = os.path.join(env['TOOLCHAIN_PATH'], 'llvm-objdump')
    env['LLVM_STRIP'] = os.path.join(env['TOOLCHAIN_PATH'], 'llvm-strip')
    env['LLVM_READELF'] = os.path.join(env['TOOLCHAIN_PATH'], 'llvm-readelf')
    env['LLVM_AR'] = os.path.join(env['TOOLCHAIN_PATH'], 'llvm-ar')
    env['LLVM_NM'] = os.path.join(env['TOOLCHAIN_PATH'], 'llvm-nm')
    env['LLVM_SIZE'] = os.path.join(env['TOOLCHAIN_PATH'], 'llvm-size')

    env['CLANG_LIB_PATH'] = os.environ.get('CLANG_LIB_PATH', os.path.join(os.path.dirname(env['TOOLCHAIN_PATH']), 'lib'))

    env['TRIPLE'] = 'riscv32-none-elf'
    env['MARCH'] = 'rv32ima'
    env['MABI'] = 'ilp32'
    env['EMULATION'] = 'elf32lriscv'

    env['IR_OPT_LEVEL'] = '0'

    env['LD_SCRIPT'] = os.environ.get('LD_SCRIPT', os.path.join(env['ROOT_DIR'], 'src/main/c/kernel/linker.ld'))
    
    env['INC_FLAGS'] = f"-I{os.path.join(env['ROOT_DIR'], 'src/main/c/kernel/include')}"
    env['IR_FLAGS'] = "-target $TRIPLE -march=$MARCH -mabi=$MABI -O0 -nostdlib -ffreestanding -fno-discard-value-names $INC_FLAGS"
    env['LLC_FLAGS'] = "-mtriple=$TRIPLE -march=riscv32 -O$IR_OPT_LEVEL"
    env['MC_FLAGS'] = "-filetype=obj -triple=$TRIPLE"
    env['LD_FLAGS'] = "-T $LD_SCRIPT -m $EMULATION -nostdlib -static"

    env['LIB_C_SRCS'] = glob.glob(os.path.join(env['ROOT_DIR'], 'src/main/c/kernel/**/*.c')) 
    env['LIB_ASM_SRCS'] = glob.glob(os.path.join(env['ROOT_DIR'], 'src/main/c/kernel/**/*.S'))

    env.VariantDir('build', '.', duplicate=0)

def Build(env):
    CreateCToIRBuilder(env)
    CreateIRToAssemblyBuilder(env)
    CreateAssemblyToObjectBuilder(env)
    CreateObjectToExecutableBuilder(env)
    CreateExecutableToBinaryBuilder(env)
    CreateExecutableToDisassemblyBuilder(env)

    c_srcs = env['LIB_C_SRCS'] + glob.glob("*.c")
    asm_srcs = env['LIB_ASM_SRCS'] + glob.glob("*.S")
    ir_targets = [f"build/{os.path.basename(src).split('.')[0]}.ll" for src in c_srcs]
    assembly_targets = [f"build/{os.path.basename(src).split('.')[0]}.s" for src in ir_targets] 
    c_object_targets = [f"build/{os.path.basename(src).split('.')[0]}.o" for src in assembly_targets]
    asm_object_targets = [f"build/{os.path.basename(src).split('.')[0]}.o" for src in asm_srcs]

    for i in range(len(c_srcs)):
        env.CtoIR(target=ir_targets[i], source=c_srcs[i])
        env.IRtoS(target=assembly_targets[i], source=ir_targets[i])
        env.StoO(target=c_object_targets[i], source=assembly_targets[i])
    for i in range(len(asm_srcs)):
        env.StoO(target=asm_object_targets[i], source=asm_srcs[i])

    elf_target = env.OtoE(target=f"build/{env['PROJECT']}.elf", source=c_object_targets + asm_object_targets)
    env.Alias('elf', elf_target)
    bin_target = env.EtoB(target=f"build/{env['PROJECT']}.bin", source=f"build/{env['PROJECT']}.elf")

    def copyKernelImage(target, source, _env):
        shutil.copy2(str(source[0]), str(target[0]))
        return 0

    image_target = env.Command(
        target=f"{env['PROJECT']}.bin",
        source=bin_target,
        action=copyKernelImage,
    )
    env.NoClean(image_target)
    env.Alias('bin', image_target)
    disassemble_target = env.EtoD(target=f"build/{env['PROJECT']}.dis", source=f"build/{env['PROJECT']}.elf")
    env.Alias('disassemble', disassemble_target)
    env.Default(image_target)

    env.Alias('clean', env.Command(
        target='clean', #fake target
        source='',
        action=[
            "rm build/ -r"
        ]
    ))

    env.Alias('sim', env.Command(
        target='sim', #fake target
        source=f"build/{env['PROJECT']}.bin",
        action=[f'cd {env["ROOT_DIR"]} && sbt "runMain yavg.test.core.VortexCoreBinTestBench $SOURCE.abspath"']
    ))


def CreateCToIRBuilder(env):

    def clean(env, target, source):
        print(f"Cleaning {[f'{t.base}.tmp.ll' for t in target]}")
        return [f"{t.base}.tmp.ll" for t in target]

    builder = Builder(
        action=[
            f"$CLANG $IR_FLAGS -S -emit-llvm $SOURCE -o ${{TARGET.base}}.tmp.ll",
            f"$OPT -S ${{TARGET.base}}.tmp.ll -o ${{TARGET.base}}.ll -load $CLANG_LIB_PATH/LLVMYAVG.so --bugpoint-enable-legacy-pm -structurizecfg  -gpgpu-branch-instrumentation" # -print-after-all" 
        ]
        ,suffix = '.ll',
        src_suffix = '.c',
        #Clean = lambda env, target, source: [f"{t.base}.tmp.ll" for t in target]
    )
    env.Append(BUILDERS={'CtoIR': builder})
    
    return builder

def CreateIRToAssemblyBuilder(env):
    builder = Builder(
        action=[
            f"$LLC $LLC_FLAGS ${{TARGET.base}}.ll -o ${{TARGET.base}}.s",
        ]
        ,suffix = '.s',
        src_suffix = '.ll'
    )
    env.Append(BUILDERS={'IRtoS': builder})
    
    return builder

def CreateAssemblyToObjectBuilder(env):
    builder = Builder(
        action=[
            #f"$LLVM_MC $MC_FLAGS $SOURCE -o $TARGET $INC_FLAGS $IR_FLAGS",
	        f"$CLANG -target $TRIPLE -march=$MARCH -mabi=$MABI -c $SOURCES -o $TARGET $INC_FLAGS"
        ]
        ,suffix = '.o',
        src_suffix = ['.s', '.S']
    )
    env.Append(BUILDERS={'StoO': builder})
    
    return builder

def CreateObjectToExecutableBuilder(env):
    builder = Builder(
        action=[
            f"$LLD $LD_FLAGS $SOURCES -o $TARGET",
        ]
        ,suffix = '.elf',
        src_suffix = '.o'
    )
    env.Append(BUILDERS={'OtoE': builder})
    
    return builder

def CreateExecutableToBinaryBuilder(env):
    builder = Builder(
        action=[
            f"$LLVM_OBJCOPY -O binary $SOURCE $TARGET --only-section=.text --only-section=.rodata --only-section=.got --only-section=.local.data --only-section=.data --only-section=.shared.data",
        ]
        ,suffix = '.bin',
        src_suffix = '.elf'
    )
    env.Append(BUILDERS={'EtoB': builder})
    
    return builder

def CreateExecutableToDisassemblyBuilder(env):
    builder = Builder(
        action=[
            f"$LLVM_OBJDUMP -d $SOURCE > $TARGET",
        ]
        ,suffix = '.dis',
        src_suffix = '.elf'
    )
    env.Append(BUILDERS={'EtoD': builder})
    
    return builder

def CreateSimulationBuilder(env):
    builder = Builder(
        action=[
            f"$LLVM_OBJCOPY -O binary $SOURCE $TARGET --only-section=.text --only-section=.rodata --only-section=.got --only-section=.local.data --only-section=.data --only-section=.shared.data",
        ]
        ,suffix = '.sim',
        src_suffix = '.elf'
    )
    env.Append(BUILDERS={'EtoS': builder})
    
    return builder
