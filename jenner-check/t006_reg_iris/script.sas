* 3. zadatak;

data iris;
	set sashelp.iris(where=(Species = 'Versicolor'));
	keep SepalLength SepalWidth;
run;

/* a) */

title 'Procjena modela obicnom linearnom regresijom';

proc reg data=iris plots(only) = () outest = out;
	model SepalWidth = SepalLength;
run;
quit;

/* Procjena regresijskog modela je y = 14.46305 + 0.23189*x  (x = SepalLength, y = SepalWidth). */
/* Standardna pogreska regresijskog koeficijenta iznosi s_x = 0.0651. */

proc print data=out;
run;
