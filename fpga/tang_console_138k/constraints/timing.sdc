create_clock -name clk -period 20 -waveform {0 10} [get_ports {clk}]
create_clock -name yavg_clk -period 100 -waveform {0 50} [get_nets {yavg_clk}] -add
