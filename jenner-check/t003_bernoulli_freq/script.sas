/*2. zadatak*/
%let seed=22334;
%let nrep=90;
data bernouli;
call streaminit(&seed);
do rep=1 to &nrep;
berni=rand('BERN',0.25);
output;
end;
run;
proc means data=bernouli mean std skewness kurtosis median;
var berni;
run;
proc freq data=bernouli;
tables berni; /* restricted to berni; original had no TABLES stmt and also
                 tabulated the loop counter rep, see meta.json */
run; /*uočite da je postotak jedinica (uspjeha) 0.269, što je blizu 0.25 */
