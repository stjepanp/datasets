/* Monte Carlo study of cross-validation error for linear discriminant
   analysis: generate two bivariate normal groups and classify with
   PROC DISCRIM's leave-one-out cross-validation. */

%let broj_replikacija = 4;
%let velicina_uzorka = 12;

/* Generiranje podataka za grupu 1 */

%let mean1x = 0;
%let sd1x = 1;
%let mean1y = 0;
%let sd1y = 1;
%let rho1xy = 0.4;
%let seed1 = 1235;


data normal1;
	call streaminit(&seed1);
	do rep = 1 to &broj_replikacija;
		do i = 1 to &velicina_uzorka;
			x1 = rand("normal");
		  	x2 = rand("normal");
		  	x = x1;
		  	y = &rho1xy * x1 + sqrt(1 - &rho1xy**2) * x2;
		  	/** transformacije u varijable sa mi1, mi2, s1, s2 ***/
		  	x = &sd1x * x + &mean1x;
		  	y = &sd1y * y + &mean1y;
			output;
		end;
 	end;
 	drop x1 x2;
run;

/* Generiranje podataka za grupu 2 */

%let mean2x = 1;
%let sd2x = 1;
%let mean2y = 1;
%let sd2y = 1;
%let rho2xy = 0.4;
%let seed2 = 5786;

data normal2;
	call streaminit(&seed2);
	do rep = 1 to &broj_replikacija;
		do i = 1 to &velicina_uzorka;
			x1 = rand("normal");
		  	x2 = rand("normal");
		  	x = x1;
		  	y = &rho2xy * x1 + sqrt(1 - &rho2xy**2) * x2;
		  	/** transformacije u varijable sa mi1,mi2, s1, s2 ***/
		  	x = &sd2x * x + &mean2x;
		  	y = &sd2y * y + &mean2y;
			output;
		end;
 	end;
 	drop x1 x2;
run;


data normal1;
	set normal1;
	grupa = 'g1';
run;

data normal2;
	set normal2;
	grupa = 'g2';
run;

data podaci;
	set normal1;
run;

proc append base = podaci data = normal2;
run;

proc sort data = podaci;
	by rep;
run;

data podaci;
	set podaci;
	id = _N_;
run;


/* Diskriminativna analiza */

PROC DISCRIM DATA = podaci
	can ncan = 4 out = can CROSSVALIDATE CROSSLIST LIST ANOVA MANOVA;
	VAR x y;
	CLASS grupa;
	ID id;
	by rep;
	PRIORS PROP;
RUN;
QUIT;
