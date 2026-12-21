module Ram_1wrs #(
    parameter integer wordCount = 0,
    parameter integer wordWidth = 0,
    parameter readUnderWrite = "dontCare",
    parameter duringWrite = "dontCare",
    parameter technology = "auto",
    parameter integer maskWidth = 1,
    parameter maskEnable = 1'b0
) (
    input  wire                         clk,
    input  wire                         en,
    input  wire                         wr,
    input  wire [ADDR_WIDTH-1:0]        addr,
    input  wire [maskWidth-1:0]         mask,
    input  wire [wordWidth-1:0]         wrData,
    output wire [wordWidth-1:0]         rdData
);
    localparam integer ADDR_WIDTH = wordCount <= 2 ? 1 : $clog2(wordCount);
    localparam integer SP_WORDS = 512;
    localparam integer BANK_COUNT = (wordCount + SP_WORDS - 1) / SP_WORDS;
    localparam integer BANK_ADDR_WIDTH = 9;
    localparam integer BANK_SEL_WIDTH = BANK_COUNT <= 2 ? 1 : $clog2(BANK_COUNT);
    localparam integer SLICE_COUNT = wordWidth / 32;

    wire [BANK_ADDR_WIDTH-1:0] bank_addr =
        ADDR_WIDTH >= BANK_ADDR_WIDTH
            ? addr[BANK_ADDR_WIDTH-1:0]
            : {{(BANK_ADDR_WIDTH-ADDR_WIDTH){1'b0}}, addr};

    wire [wordWidth-1:0] bank_rdData [0:BANK_COUNT-1];

    genvar bank, slice;
    generate
        if ((wordWidth == 0) || (wordWidth % 32 != 0) || (maskWidth != wordWidth / 8) || !maskEnable) begin : unsupported
            initial begin
                $error("Ram_1wrs Gowin wrapper supports wordWidth=32*N, maskWidth=wordWidth/8, maskEnable=1");
            end
        end

        if (BANK_COUNT == 1) begin : single_bank
            assign rdData = bank_rdData[0];

            for (slice = 0; slice < SLICE_COUNT; slice = slice + 1) begin : slices
                SP ram (
                    .DO(bank_rdData[0][slice*32 +: 32]),
                    .CLK(clk),
                    .OCE(1'b1),
                    .CE(en),
                    .RESET(1'b0),
                    .WRE(wr),
                    .BLKSEL(3'b000),
                    .AD({bank_addr, 1'b0, mask[slice*4 +: 4]}),
                    .DI(wrData[slice*32 +: 32])
                );
                defparam ram.READ_MODE = 1'b0;
                defparam ram.WRITE_MODE = 2'b00;
                defparam ram.BIT_WIDTH = 32;
                defparam ram.BLK_SEL = 3'b000;
                defparam ram.RESET_MODE = "SYNC";
            end
        end else begin : multi_bank
            wire [BANK_SEL_WIDTH-1:0] bank_sel = addr[ADDR_WIDTH-1:BANK_ADDR_WIDTH];
            reg [BANK_SEL_WIDTH-1:0] bank_sel_reg;
            reg [wordWidth-1:0] rd_mux;

            assign rdData = rd_mux;

            integer i;
            always @(*) begin
                rd_mux = {wordWidth{1'b0}};
                for (i = 0; i < BANK_COUNT; i = i + 1) begin
                    if (bank_sel_reg == i[BANK_SEL_WIDTH-1:0]) begin
                        rd_mux = bank_rdData[i];
                    end
                end
            end

            always @(posedge clk) begin
                if (en) begin
                    bank_sel_reg <= bank_sel;
                end
            end

            for (bank = 0; bank < BANK_COUNT; bank = bank + 1) begin : banks
                wire bank_en = en && (bank_sel == bank[BANK_SEL_WIDTH-1:0]);
                for (slice = 0; slice < SLICE_COUNT; slice = slice + 1) begin : slices
                    SP ram (
                        .DO(bank_rdData[bank][slice*32 +: 32]),
                        .CLK(clk),
                        .OCE(1'b1),
                        .CE(bank_en),
                        .RESET(1'b0),
                        .WRE(wr),
                        .BLKSEL(3'b000),
                        .AD({bank_addr, 1'b0, mask[slice*4 +: 4]}),
                        .DI(wrData[slice*32 +: 32])
                    );
                    defparam ram.READ_MODE = 1'b0;
                    defparam ram.WRITE_MODE = 2'b00;
                    defparam ram.BIT_WIDTH = 32;
                    defparam ram.BLK_SEL = 3'b000;
                    defparam ram.RESET_MODE = "SYNC";
                end
            end
        end
    endgenerate
endmodule
