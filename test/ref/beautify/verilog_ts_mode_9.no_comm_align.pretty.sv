if (1) begin
    a = 1;
end
my_cell u_cell (
    .CP (clk_in), // input
    .TE (se),     // input
    .E  (en),
    .Q  (clk_out) // output
);
