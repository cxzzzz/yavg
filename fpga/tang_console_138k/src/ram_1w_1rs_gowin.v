module Ram_1w_1rs #(
    parameter integer wordCount = 0,
    parameter integer wordWidth = 0,
    parameter clockCrossing = 1'b0,
    parameter technology = "auto",
    parameter readUnderWrite = "dontCare",
    parameter integer wrAddressWidth = 0,
    parameter integer wrDataWidth = 0,
    parameter integer wrMaskWidth = 1,
    parameter wrMaskEnable = 1'b0,
    parameter integer rdAddressWidth = 0,
    parameter integer rdDataWidth = 0,
    parameter integer rdLatency = 1
) (
    input  wire                      wr_clk,
    input  wire                      wr_en,
    input  wire [wrMaskWidth-1:0]    wr_mask,
    input  wire [wrAddressWidth-1:0] wr_addr,
    input  wire [wrDataWidth-1:0]    wr_data,
    input  wire                      rd_clk,
    input  wire                      rd_en,
    input  wire [rdAddressWidth-1:0] rd_addr,
    input  wire                      rd_dataEn,
    output wire [rdDataWidth-1:0]    rd_data
);
    localparam integer SDP_WORDS = 512;
    localparam integer BANK_COUNT = (wordCount + SDP_WORDS - 1) / SDP_WORDS;
    localparam integer BANK_ADDR_WIDTH = 9;
    localparam integer BANK_SEL_WIDTH = BANK_COUNT <= 2 ? 1 : $clog2(BANK_COUNT);
    localparam integer SLICE_COUNT = wordWidth / 32;

    wire [BANK_ADDR_WIDTH-1:0] bank_wr_addr =
        wrAddressWidth >= BANK_ADDR_WIDTH
            ? wr_addr[BANK_ADDR_WIDTH-1:0]
            : {{(BANK_ADDR_WIDTH-wrAddressWidth){1'b0}}, wr_addr};

    wire [BANK_ADDR_WIDTH-1:0] bank_rd_addr =
        rdAddressWidth >= BANK_ADDR_WIDTH
            ? rd_addr[BANK_ADDR_WIDTH-1:0]
            : {{(BANK_ADDR_WIDTH-rdAddressWidth){1'b0}}, rd_addr};

    wire [wordWidth-1:0] bank_rdData [0:BANK_COUNT-1];

    genvar bank, slice;
    generate
        if ((wordWidth == 0) || (wordWidth % 32 != 0) || (wrDataWidth != wordWidth) ||
            (rdDataWidth != wordWidth) || (wrMaskWidth != wordWidth / 8) ||
            !wrMaskEnable || (rdLatency != 1)) begin : unsupported
            initial begin
                $error("Ram_1w_1rs Gowin wrapper supports symmetric 32*N width, byte mask, rdLatency=1");
            end
        end

        if (BANK_COUNT == 1) begin : single_bank
            assign rd_data = bank_rdData[0];

            for (slice = 0; slice < SLICE_COUNT; slice = slice + 1) begin : slices
                SDPB ram (
                    .DO(bank_rdData[0][slice*32 +: 32]),
                    .DI(wr_data[slice*32 +: 32]),
                    .BLKSELA(3'b000),
                    .BLKSELB(3'b000),
                    .ADA({bank_wr_addr, 1'b0, wr_mask[slice*4 +: 4]}),
                    .ADB({bank_rd_addr, 5'b00000}),
                    .CLKA(wr_clk),
                    .CLKB(rd_clk),
                    .CEA(wr_en),
                    .CEB(rd_en),
                    .OCE(rd_dataEn),
                    .RESET(1'b0)
                );
                defparam ram.READ_MODE = 1'b0;
                defparam ram.BIT_WIDTH_0 = 32;
                defparam ram.BIT_WIDTH_1 = 32;
                defparam ram.BLK_SEL_0 = 3'b000;
                defparam ram.BLK_SEL_1 = 3'b000;
                defparam ram.RESET_MODE = "SYNC";
            end
        end else begin : multi_bank
            wire [BANK_SEL_WIDTH-1:0] wr_bank_sel = wr_addr[wrAddressWidth-1:BANK_ADDR_WIDTH];
            wire [BANK_SEL_WIDTH-1:0] rd_bank_sel = rd_addr[rdAddressWidth-1:BANK_ADDR_WIDTH];
            reg  [BANK_SEL_WIDTH-1:0] rd_bank_sel_reg;
            reg  [wordWidth-1:0] rd_mux;

            assign rd_data = rd_mux;

            integer i;
            always @(*) begin
                rd_mux = {wordWidth{1'b0}};
                for (i = 0; i < BANK_COUNT; i = i + 1) begin
                    if (rd_bank_sel_reg == i[BANK_SEL_WIDTH-1:0]) begin
                        rd_mux = bank_rdData[i];
                    end
                end
            end

            always @(posedge rd_clk) begin
                if (rd_en) begin
                    rd_bank_sel_reg <= rd_bank_sel;
                end
            end

            for (bank = 0; bank < BANK_COUNT; bank = bank + 1) begin : banks
                wire bank_wr_en = wr_en && (wr_bank_sel == bank[BANK_SEL_WIDTH-1:0]);
                wire bank_rd_en = rd_en && (rd_bank_sel == bank[BANK_SEL_WIDTH-1:0]);
                for (slice = 0; slice < SLICE_COUNT; slice = slice + 1) begin : slices
                    SDPB ram (
                        .DO(bank_rdData[bank][slice*32 +: 32]),
                        .DI(wr_data[slice*32 +: 32]),
                        .BLKSELA(3'b000),
                        .BLKSELB(3'b000),
                        .ADA({bank_wr_addr, 1'b0, wr_mask[slice*4 +: 4]}),
                        .ADB({bank_rd_addr, 5'b00000}),
                        .CLKA(wr_clk),
                        .CLKB(rd_clk),
                        .CEA(bank_wr_en),
                        .CEB(bank_rd_en),
                        .OCE(rd_dataEn),
                        .RESET(1'b0)
                    );
                    defparam ram.READ_MODE = 1'b0;
                    defparam ram.BIT_WIDTH_0 = 32;
                    defparam ram.BIT_WIDTH_1 = 32;
                    defparam ram.BLK_SEL_0 = 3'b000;
                    defparam ram.BLK_SEL_1 = 3'b000;
                    defparam ram.RESET_MODE = "SYNC";
                end
            end
        end
    endgenerate
endmodule
