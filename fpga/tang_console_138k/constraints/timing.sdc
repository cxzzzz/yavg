create_clock -name clk -period 20 -waveform {0 10} [get_ports {clk}]
create_clock -name yavg_clk -period 20 -waveform {0 10} [get_nets {u_pll_clkout1}]
create_clock -name jtag_tck -period 100 -waveform {0 50} [get_nets {u_jtag_tck_o}]
set_clock_groups -asynchronous -group [get_clocks {clk}] -group [get_clocks {yavg_clk}] -group [get_clocks {jtag_tck}]
