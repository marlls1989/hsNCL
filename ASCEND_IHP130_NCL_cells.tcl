define_template -type delay \
	-index_1 {7.2e-3 0.126 0.2448 0.4824 0.9582 1.9092 3.8106} \
	-index_2 {1.0e-3 1.17e-2 1.95e-2 3.24e-2 5.4e-2 9.0e-2 0.15} \
	delay_template_X0

define_template -type power \
	-index_1 {7.2e-3 0.126 0.2448 0.4824 0.9582 1.9092 3.8106} \
	-index_2 {1.0e-3 1.17e-2 1.95e-2 3.24e-2 5.4e-2 9.0e-2 0.15} \
	power_template_X0

define_template -type constraint \
	-index_1 {7.2e-3 0.126 0.2448 0.4824 0.9582 1.9092 3.8106} \
	-index_2 {7.2e-3 0.126 0.2448 0.4824 0.9582 1.9092 3.8106} \
	constraint_template_X0

define_template -type delay \
	-index_1 {7.2e-3 0.126 0.2448 0.4824 0.9582 1.9092 3.8106} \
	-index_2 {1.0e-3 2.34e-2 3.9e-2 6.48e-2 0.108 0.18 0.3} \
	delay_template_X1

define_template -type power \
	-index_1 {7.2e-3 0.126 0.2448 0.4824 0.9582 1.9092 3.8106} \
	-index_2 {1.0e-3 2.34e-2 3.9e-2 6.48e-2 0.108 0.18 0.3} \
	power_template_X1

define_template -type constraint \
	-index_1 {7.2e-3 0.126 0.2448 0.4824 0.9582 1.9092 3.8106} \
	-index_2 {7.2e-3 0.126 0.2448 0.4824 0.9582 1.9092 3.8106} \
	constraint_template_X1

define_template -type delay \
	-index_1 {7.2e-3 0.126 0.2448 0.4824 0.9582 1.9092 3.8106} \
	-index_2 {1.0e-3 4.68e-2 7.8e-2 0.1296 0.216 0.36 0.6} \
	delay_template_X2

define_template -type power \
	-index_1 {7.2e-3 0.126 0.2448 0.4824 0.9582 1.9092 3.8106} \
	-index_2 {1.0e-3 4.68e-2 7.8e-2 0.1296 0.216 0.36 0.6} \
	power_template_X2

define_template -type constraint \
	-index_1 {7.2e-3 0.126 0.2448 0.4824 0.9582 1.9092 3.8106} \
	-index_2 {7.2e-3 0.126 0.2448 0.4824 0.9582 1.9092 3.8106} \
	constraint_template_X2

define_cell \
	-output {Q} \
	-async {A M P} \
	-pinlist {A M P Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	ACELEM1X0

define_cell \
	-output {Q} \
	-async {A M P} \
	-pinlist {A M P Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	ACELEM1X1

define_cell \
	-output {Q} \
	-async {A M P} \
	-pinlist {A M P Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	ACELEM1X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCL1W1111OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCL1W1111OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCL1W1111OF4X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCL1W111OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCL1W111OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCL1W111OF3X2

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCL1W11OF2X0

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCL1W11OF2X1

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCL1W11OF2X2

define_cell \
	-input {A} \
	-output {Q} \
	-pinlist {A Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCL1W1OF1X0

define_cell \
	-input {A} \
	-output {Q} \
	-pinlist {A Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCL1W1OF1X1

define_cell \
	-input {A} \
	-output {Q} \
	-pinlist {A Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCL1W1OF1X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCL2W111OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCL2W111OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCL2W111OF3X2

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCL2W11OF2X0

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCL2W11OF2X1

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCL2W11OF2X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCL2W211OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCL2W211OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCL2W211OF3X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCL3W111OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCL3W111OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCL3W111OF3X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCL3W211OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCL3W211OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCL3W211OF3X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCL3W3111OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCL3W3111OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCL3W3111OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCL4W1111OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCL4W1111OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCL4W1111OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLAO22OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLAO22OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLAO22OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLOA22OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLOA22OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLOA22OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLP1W1111OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLP1W1111OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLP1W1111OF4X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLP1W111OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLP1W111OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLP1W111OF3X2

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLP1W11OF2X0

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLP1W11OF2X1

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLP1W11OF2X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLP2W111OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLP2W111OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLP2W111OF3X2

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLP2W11OF2X0

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLP2W11OF2X1

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLP2W11OF2X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLP2W211OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLP2W211OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLP2W211OF3X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLP3W111OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLP3W111OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLP3W111OF3X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLP3W211OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLP3W211OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLP3W211OF3X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLP4W1111OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLP4W1111OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLP4W1111OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLP4W3111OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLP4W3111OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLP4W3111OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLPAO22OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLPAO22OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLPAO22OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	INCLPOA22OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	INCLPOA22OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	INCLPOA22OF4X2

define_cell \
	-output {X Y} \
	-async {A B} \
	-pinlist {A B X Y} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	MUTX1

define_cell \
	-output {X Y} \
	-async {A B} \
	-pinlist {A B X Y} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	MUTX2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCL1W1111OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCL1W1111OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCL1W1111OF4X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCL1W111OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCL1W111OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCL1W111OF3X2

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCL1W11OF2X0

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCL1W11OF2X1

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCL1W11OF2X2

define_cell \
	-input {A} \
	-output {Q} \
	-pinlist {A Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCL1W1OF1X0

define_cell \
	-input {A} \
	-output {Q} \
	-pinlist {A Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCL1W1OF1X1

define_cell \
	-input {A} \
	-output {Q} \
	-pinlist {A Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCL1W1OF1X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCL2W111OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCL2W111OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCL2W111OF3X2

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCL2W11OF2X0

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCL2W11OF2X1

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCL2W11OF2X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCL2W211OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCL2W211OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCL2W211OF3X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCL3W111OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCL3W111OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCL3W111OF3X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCL3W211OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCL3W211OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCL3W211OF3X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCL3W3111OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCL3W3111OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCL3W3111OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCL4W1111OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCL4W1111OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCL4W1111OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLAO22OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLAO22OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLAO22OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLOA22OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLOA22OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLOA22OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLP1W1111OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLP1W1111OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLP1W1111OF4X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLP1W111OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLP1W111OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLP1W111OF3X2

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLP1W11OF2X0

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLP1W11OF2X1

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLP1W11OF2X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLP2W111OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLP2W111OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLP2W111OF3X2

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLP2W11OF2X0

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLP2W11OF2X1

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLP2W11OF2X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLP2W211OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLP2W211OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLP2W211OF3X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLP3W111OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLP3W111OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLP3W111OF3X2

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLP3W211OF3X0

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLP3W211OF3X1

define_cell \
	-input {A B C} \
	-output {Q} \
	-pinlist {A B C Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLP3W211OF3X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLP4W1111OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLP4W1111OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLP4W1111OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLP4W3111OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLP4W3111OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLP4W3111OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLPAO22OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLPAO22OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLPAO22OF4X2

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	NCLPOA22OF4X0

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	NCLPOA22OF4X1

define_cell \
	-input {A B C D} \
	-output {Q} \
	-pinlist {A B C D Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	NCLPOA22OF4X2

define_cell \
	-output {Q} \
	-async {A M P RN} \
	-pinlist {A M P RN Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	RACELEM1X0

define_cell \
	-output {Q} \
	-async {A M P RN} \
	-pinlist {A M P RN Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	RACELEM1X1

define_cell \
	-output {Q} \
	-async {A M P RN} \
	-pinlist {A M P RN Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	RACELEM1X2

define_cell \
	-output {X Y} \
	-async {A B RN} \
	-pinlist {A B RN X Y} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	RMUTX1

define_cell \
	-input {A B} \
	-output {Q} \
	-async {RN} \
	-pinlist {A B RN Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	RNCL2W11OF2X0

define_cell \
	-input {A B} \
	-output {Q} \
	-async {RN} \
	-pinlist {A B RN Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	RNCL2W11OF2X1

define_cell \
	-input {A B} \
	-output {Q} \
	-async {RN} \
	-pinlist {A B RN Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	RNCL2W11OF2X2

define_cell \
	-input {A B} \
	-output {Q} \
	-async {RN S} \
	-pinlist {A B RN S Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	RSNCL2W11OF2X0

define_cell \
	-input {A B} \
	-output {Q} \
	-async {RN S} \
	-pinlist {A B RN S Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	RSNCL2W11OF2X1

define_cell \
	-input {A B} \
	-output {Q} \
	-async {RN S} \
	-pinlist {A B RN S Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	RSNCL2W11OF2X2

define_cell \
	-input {A B} \
	-output {Q} \
	-async {S} \
	-pinlist {A B S Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	SNCL2W11OF2X0

define_cell \
	-input {A B} \
	-output {Q} \
	-async {S} \
	-pinlist {A B S Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	SNCL2W11OF2X1

define_cell \
	-input {A B} \
	-output {Q} \
	-async {S} \
	-pinlist {A B S Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	SNCL2W11OF2X2

define_cell \
	-input {A B} \
	-output {Q} \
	-async {RN S} \
	-pinlist {A B RN S Q} \
	-delay delay_template_X0 \
	-power power_template_X0 \
	-constrain constraint_template_X0 \
	SRNCL2W11OF2X0

define_cell \
	-input {A B} \
	-output {Q} \
	-async {RN S} \
	-pinlist {A B RN S Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	SRNCL2W11OF2X1

define_cell \
	-input {A B} \
	-output {Q} \
	-async {RN S} \
	-pinlist {A B RN S Q} \
	-delay delay_template_X2 \
	-power power_template_X2 \
	-constrain constraint_template_X2 \
	SRNCL2W11OF2X2

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	XNOR2X1

define_cell \
	-input {A B} \
	-output {Q} \
	-pinlist {A B Q} \
	-delay delay_template_X1 \
	-power power_template_X1 \
	-constrain constraint_template_X1 \
	XOR2X1

