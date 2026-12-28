# Generate Gowin DDR3 Memory Interface IP for Tang Console 138K (2x512MiB, 32-bit DQ, 1:4 @ 400MHz)
if {$argc < 1} {
    puts "usage: gen-ddr3-ip.tcl <project.gprj> ?out_dir?"
    exit 2
}

set project_file [lindex $argv 0]
set out_dir [expr {$argc >= 2 ? [lindex $argv 1] : "src"}]

open_project $project_file
create_ipc -name ddr3 -dir $out_dir -force -language Verilog -module_name DDR3_Memory_Interface_Top -file_name ddr3_memory_interface
set ip [get_ips DDR3_Memory_Interface_Top]

set_property -dict [list \
    CONFIG.User_Interface {Controller} \
    CONFIG.Memory_Type {Components} \
    CONFIG.Memory_Clock {400} \
    CONFIG.CLK_Ratio {1:4} \
    CONFIG.Dq_Width {32} \
    CONFIG.Dram_Width {16} \
    CONFIG.Ecc {false} \
    CONFIG.Rank_Address {1} \
    CONFIG.Bank_Address {3} \
    CONFIG.Row_Address {15} \
    CONFIG.Column_Address {10} \
    CONFIG.Burst_Mode {8} \
    CONFIG.Burst_Type {SEQ} \
    CONFIG.CAS_Latency {6} \
    CONFIG.CW_Latency {5} \
    CONFIG.Additive_Latency {0} \
    CONFIG.Wrire_Recovery {6} \
    CONFIG.Rtt_Nom {40} \
    CONFIG.Rtt_Wr {OFF} \
    CONFIG.Addr_Cmd_Mode {1T} \
    CONFIG.OUTPUT_DRV {HIGH} \
    CONFIG.User_Refresh {false} \
    CONFIG.tCKE_Period {10000} \
    CONFIG.tFAW_Period {40000} \
    CONFIG.tRAS_Period {37500} \
    CONFIG.tRC_Period {55000} \
    CONFIG.tRCD_Period {15000} \
    CONFIG.tREFI_Period {7800000} \
    CONFIG.tRFC_Period {260000} \
    CONFIG.tRP_Period {15000} \
    CONFIG.tRRD_Period {10000} \
    CONFIG.tRTP_Period {7500} \
    CONFIG.tWTR_Period {7500} \
    CONFIG.tDLLK {512} \
    CONFIG.MC_BSRAM {true} \
    CONFIG.MC_SSRAM {false} \
    CONFIG.MC_REG {false} \
    CONFIG.AXI4_Interface {false} \
] $ip

generate_target $ip
exit
