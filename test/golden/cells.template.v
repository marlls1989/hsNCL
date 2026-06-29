primitive ACELEM11_Q(Q, C, M, P);
output Q;
input  C, M, P;
reg    Q;
table
	0 0 ? : ? : 0;
	0 1 ? : ? : -;
	1 ? 0 : ? : -;
	1 ? 1 : ? : 1;
	? 1 0 : ? : -;
endtable
endprimitive
`celldefine
module ACELEM11_X1(Q, C, M, P);
output Q;
input  C, M, P;
specify
	(C => Q) = (0.1, 0.1);
	(M => Q) = (0.1, 0.1);
	(P => Q) = (0.1, 0.1);
endspecify
ACELEM11_Q u_ACELEM11_Q (Q, C, M, P);
endmodule
`endcelldefine
primitive CELEM2_Q(Q, A, B);
output Q;
input  A, B;
reg    Q;
table
	0 0 : ? : 0;
	0 1 : ? : -;
	1 0 : ? : -;
	1 1 : ? : 1;
endtable
endprimitive
`celldefine
module CELEM2_X1(Q, A, B, G);
output Q;
input  A, B, G;
specify
	(A => Q) = (0.1, 0.1);
	(B => Q) = (0.1, 0.1);
	(G => Q) = (0.1, 0.1);
endspecify
CELEM2_Q u_CELEM2_Q (Q, A, B);
endmodule
`endcelldefine
primitive DRLATCH_Q1(Q1, C1, C2, M1, M2, P1, P2, Q2, R);
output Q1;
input  C1, C2, M1, M2, P1, P2, Q2, R;
reg    Q1;
table
	0 ? 0 0 ? ? ? ? : ? : 0;
	0 ? 1 ? ? ? ? 0 : ? : -;
	0 ? ? 1 ? ? ? 0 : ? : -;
	1 ? ? ? 0 ? ? 0 : ? : -;
	1 ? ? ? 1 1 ? 0 : ? : 1;
	1 ? ? ? ? 0 ? 0 : ? : -;
	? ? 1 ? 0 ? ? 0 : ? : -;
	? ? 1 ? ? 0 ? 0 : ? : -;
	? ? ? 1 0 ? ? 0 : ? : -;
	? ? ? 1 ? 0 ? 0 : ? : -;
	? ? ? ? ? ? ? 1 : ? : 0;
endtable
endprimitive
primitive DRLATCH_Q2(Q2, C1, C2, M1, M2, P1, P2, Q1, R);
output Q2;
input  C1, C2, M1, M2, P1, P2, Q1, R;
reg    Q2;
table
	? 0 0 0 ? ? ? ? : ? : 0;
	? 0 ? ? ? ? 0 ? : ? : 0;
	? 1 ? ? 1 1 ? 0 : ? : 1;
	? 1 ? ? ? ? 1 0 : ? : 1;
	? ? 1 ? ? ? 1 0 : ? : 1;
	? ? ? 1 ? ? 1 0 : ? : 1;
	? ? ? ? 0 ? 0 ? : ? : 0;
	? ? ? ? ? 0 0 ? : ? : 0;
	? ? ? ? ? ? ? 1 : ? : 0;
endtable
endprimitive
`celldefine
module DRLATCH_X1(Q1, Q2, C1, C2, G, M1, M2, P1, P2, R);
output Q1, Q2;
input  C1, C2, G, M1, M2, P1, P2, R;
specify
	(C1 => Q1) = (0.1, 0.1);
	(C1 => Q2) = (0.1, 0.1);
	(C2 => Q1) = (0.1, 0.1);
	(C2 => Q2) = (0.1, 0.1);
	(G => Q1) = (0.1, 0.1);
	(G => Q2) = (0.1, 0.1);
	(M1 => Q1) = (0.1, 0.1);
	(M1 => Q2) = (0.1, 0.1);
	(M2 => Q1) = (0.1, 0.1);
	(M2 => Q2) = (0.1, 0.1);
	(P1 => Q1) = (0.1, 0.1);
	(P1 => Q2) = (0.1, 0.1);
	(P2 => Q1) = (0.1, 0.1);
	(P2 => Q2) = (0.1, 0.1);
	(R => Q1) = (0.1, 0.1);
	(R => Q2) = (0.1, 0.1);
endspecify
DRLATCH_Q1 u_DRLATCH_Q1 (Q1, C1, C2, M1, M2, P1, P2, Q2, R);
DRLATCH_Q2 u_DRLATCH_Q2 (Q2, C1, C2, M1, M2, P1, P2, Q1, R);
endmodule
`endcelldefine
primitive RACELEM21_Q(Q, C, M1, M2, P1, P2, R);
output Q;
input  C, M1, M2, P1, P2, R;
reg    Q;
table
	0 0 0 ? ? ? : ? : 0;
	0 1 ? ? ? 0 : ? : -;
	0 ? 1 ? ? 0 : ? : -;
	1 ? ? 0 ? 0 : ? : -;
	1 ? ? 1 1 0 : ? : 1;
	1 ? ? ? 0 0 : ? : -;
	? 1 ? 0 ? 0 : ? : -;
	? 1 ? ? 0 0 : ? : -;
	? ? 1 0 ? 0 : ? : -;
	? ? 1 ? 0 0 : ? : -;
	? ? ? ? ? 1 : ? : 0;
endtable
endprimitive
`celldefine
module RACELEM21_X1(Q, C, G, M1, M2, P1, P2, R);
output Q;
input  C, G, M1, M2, P1, P2, R;
specify
	(C => Q) = (0.1, 0.1);
	(G => Q) = (0.1, 0.1);
	(M1 => Q) = (0.1, 0.1);
	(M2 => Q) = (0.1, 0.1);
	(P1 => Q) = (0.1, 0.1);
	(P2 => Q) = (0.1, 0.1);
	(R => Q) = (0.1, 0.1);
endspecify
RACELEM21_Q u_RACELEM21_Q (Q, C, M1, M2, P1, P2, R);
endmodule
`endcelldefine
primitive RCELEM2_Q(Q, A, B, R);
output Q;
input  A, B, R;
reg    Q;
table
	0 0 ? : ? : 0;
	0 1 0 : ? : -;
	0 ? 1 : ? : 0;
	1 0 0 : ? : -;
	1 1 ? : ? : 1;
	? 0 1 : ? : 0;
endtable
endprimitive
`celldefine
module RCELEM2_X1(Q, A, B, G, R);
output Q;
input  A, B, G, R;
specify
	(A => Q) = (0.1, 0.1);
	(B => Q) = (0.1, 0.1);
	(G => Q) = (0.1, 0.1);
	(R => Q) = (0.1, 0.1);
endspecify
RCELEM2_Q u_RCELEM2_Q (Q, A, B, R);
endmodule
`endcelldefine
primitive SCELEM2_Q(Q, A, B, S);
output Q;
input  A, B, S;
reg    Q;
table
	0 0 0 : ? : 0;
	0 1 0 : ? : -;
	1 0 0 : ? : -;
	1 1 ? : ? : 1;
	? ? 1 : ? : 1;
endtable
endprimitive
`celldefine
module SCELEM2_X1(Q, A, B, G, S);
output Q;
input  A, B, G, S;
specify
	(A => Q) = (0.1, 0.1);
	(B => Q) = (0.1, 0.1);
	(G => Q) = (0.1, 0.1);
	(S => Q) = (0.1, 0.1);
endspecify
SCELEM2_Q u_SCELEM2_Q (Q, A, B, S);
endmodule
`endcelldefine
