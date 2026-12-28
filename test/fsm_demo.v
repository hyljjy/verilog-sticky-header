// Demo design for verilog-sticky-header (made up for this repository).
module
  fsm_demo #(
    parameter WIDTH = 8
  ) (
    input                  clk,
    input                  rstn,
    input                  start,
    input                  pause,
    input                  abort,
    input                  fifo_empty,
    input                  fifo_full,
    input      [WIDTH-1:0] din,
    output reg [WIDTH-1:0] dout,
    output reg             busy
  );

  localparam IDLE = 3'd0, LOAD = 3'd1, RUN = 3'd2, FLUSH = 3'd3, DONE = 3'd4;

  reg [2:0] state, next_state;
  reg [3:0] count;

  always @(posedge clk or negedge rstn)
    if (~rstn)
      state <= IDLE;
    else
      state <= next_state;

  always @(*) begin
    next_state = state;
    case (state)
      IDLE:
        if (start & ~fifo_empty)
          next_state = LOAD;

      LOAD: begin // fetch the first word
        if (abort)
          next_state = IDLE;
        else if (~fifo_empty)
          next_state = RUN;
      end

      RUN:
        if (abort)
          next_state = FLUSH;
        else if (pause) begin
          if (fifo_full)
            next_state = FLUSH;
          else if (count == 4'd15)
            next_state = DONE;
          else
            next_state = RUN;
        end
        else if (fifo_empty)
          next_state = DONE;

      FLUSH:
        if (fifo_empty)
          next_state = IDLE;

      DONE:
        next_state = IDLE;

      default: next_state = IDLE;
    endcase
  end

  counter
    #(.WIDTH (4))
  u_counter
    (
     .clk   (clk),
     .rstn  (rstn),
     .en    (state == RUN),
     .clear (state == IDLE),
     .count (count)
     );

  always @(posedge clk or negedge rstn)
    if (~rstn) begin
      dout <= {WIDTH{1'b0}};
      busy <= 1'b0;
    end
    else begin
      dout <= din;
      busy <= (state != IDLE);
    end

endmodule
