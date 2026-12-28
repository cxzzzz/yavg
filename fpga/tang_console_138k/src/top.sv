module top(
    input  wire clk,
    input  wire resetn,
    input  wire jtag_tms,
    input  wire jtag_tdi,
    output wire jtag_tdo,
    input  wire jtag_tck,
    input  wire rxp,
    output wire txp
);

    wire yavg_clk;
    wire pll_resetn;
    reg  [3:0] reset_sync;

    Gowin_PLL u_pll(
        .clkin(clk),
        .init_clk(clk),
        .enclk0(1'b0),
        .enclk1(1'b1),
        .enclk2(1'b0),
        .clkout0(),
        .clkout1(yavg_clk),
        .clkout2(),
        .lock(),
        .reset(!resetn)
    );

    always @(posedge yavg_clk or negedge resetn) begin
        if (!resetn) begin
            reset_sync <= 4'b0000;
        end else begin
            reset_sync <= {reset_sync[2:0], 1'b1};
        end
    end

    assign pll_resetn = reset_sync[3];

    TangConsoleYavgTop u_yavg(
        .jtag_tms(jtag_tms),
        .jtag_tdi(jtag_tdi),
        .jtag_tdo(jtag_tdo),
        .jtag_tck(jtag_tck),
        .rxp(rxp),
        .txp(txp),
        .clk(yavg_clk),
        .resetn(pll_resetn)
    );

endmodule
