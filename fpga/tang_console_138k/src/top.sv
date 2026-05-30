module top(
    input  wire clk,
    input  wire resetn,
    input  wire rxp,
    output wire txp,
    output wire done_led,
    output wire ready_led,
    output wire sys_act
);

    wire yavg_clk;
    wire pll_resetn;
    reg  [3:0] reset_sync;

    Gowin_PLL u_pll(
        .clkin(clk),
        .init_clk(clk),
        .clkout0(yavg_clk)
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
        .rxp(rxp),
        .txp(txp),
        .done_led(done_led),
        .ready_led(ready_led),
        .sys_act(sys_act),
        .clk(yavg_clk),
        .resetn(pll_resetn)
    );

endmodule
