create_clock -name clk -period 20 -waveform {0 10} [get_ports {clk}]
create_clock -name yavg_clk -period 166.667 -waveform {0 83.333} [get_nets {yavg_clk}] -add
