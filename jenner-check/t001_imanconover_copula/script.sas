/********************************************************************
 Reordering Multivariate Data: The Iman-Conover Method
 *******************************************************************/

/* Use Iman-Conover method to generate MV data with known marginals
   and known rank correlation. */
proc iml;
start ImanConoverTransform(Y, C);
   X = Y;
   N = nrow(X);
   R = J(N, ncol(X));
   /* compute scores of each column */
   do i = 1 to ncol(X);
      h = quantile("Normal", rank(X[,i])/(N+1) );
      R[,i] = h;
   end;
   /* these matrices are transposes of those in Iman & Conover */
   Q = root(corr(R));
   P = root(C);
   S = solve(Q,P);                      /* same as  S = inv(Q) * P; */
   M = R*S;             /* M has rank correlation close to target C */

   /* reorder columns of X to have same ranks as M.
      In Iman-Conover (1982), the matrix is called R_B. */
   do i = 1 to ncol(M);
      rank = rank(M[,i]);
      tmp = X[,i];       /* TYPO in first edition */
      call sort(tmp);
      X[,i] = tmp[rank];
   end;
   return( X );
finish;

/* Step 1: Specify marginal distributions */
call randseed(1);
N = 100;
A = j(N,4);   y = j(N,1);
call randgen(y, "Normal");    A[,1] = y;
call randgen(y, "Lognormal"); A[,2] = y;
call randgen(y, "Expo");      A[,3] = y;
call randgen(y, "Uniform");   A[,4] = y;

/* Step 2: specify target rank correlation */
C = { 1.00  0.75 -0.70  0,
      0.75  1.00 -0.95  0,
     -0.70 -0.95  1.00 -0.2,
      0     0    -0.2   1.0};

X = ImanConoverTransform(A, C);
RankCorr = corr(X, "Spearman");
print RankCorr[format=5.2];

/* write to SAS data set */
create MVData from X[c=("x1":"x4")];  append from X;  close MVData;
quit;

/*2. zadatak*/
data podaci;
set sashelp.cars (keep=INVOICE MPG_City Weight);
run;
/*a) dio*/
proc corr data=podaci Spearman noprob plots=matrix(hist);
   title "Data from SASHELP.CARS";
   var INVOICE MPG_City Weight;
run;
