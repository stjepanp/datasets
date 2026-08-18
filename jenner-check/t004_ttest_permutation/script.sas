data  studija;
 input skupina   rezultat @@;
 datalines;
2 4.3 2 4.9 2 3.6 2 4.2 2 5.1 2 4.6 2 3.8
1 5.1 1 4.7 1 5.6 1 4.9 1 5.0 1 4.9 1 5.3 1 5.4 1 5.5
;
run;

/*** a ***/

ods graphics off;

proc ttest data=studija;
  var rezultat;
  class skupina;
 run;
 /*p-vrijednost=0.1339, ne odbacujemo Ho*/


data grupe;
 set studija;
 rename skupina=grupa;
 id=_N_;
 run;

%let n_perm=80;

/*** b ***/

 proc means data= grupe nway noprint;
  var rezultat;
  class grupa;
  output out=means mean=mean;
  run;

proc transpose data=means out=means_t;
 var mean;
 id grupa;
 run;

 data means_t;
  set means_t;
  abs_diff=abs(_1-_2);
 run;


    proc plan seed=12543 ;
      factors     rep=&n_perm random
                  id  = 16 /noprint
 ;
      output out=approxperm;
run;

proc print data=means_t;
run;
