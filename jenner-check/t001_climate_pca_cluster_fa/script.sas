/* Adapted from 報告.sas (Alaska-Climate-Analysis) for Jenner.
   The original PROC IMPORT reads a local climate.xls
   (C:\Users\user\Documents\多變量資料分析\climate.xls) that isn't available
   here, so this bundle builds the same 17-variable climate table
   (Year, AO, AO_wint, AO_summ, NPI, NPI_spring, NPI_winter, Temp, Temp_summ,
   Temp_wint, Rain, Rain_summ, Rain_wint, Ice, Ice_JanJul, Ice_OctDec,
   IceCover, IceFreeDays) inline instead of importing it, at the same
   column names and roughly the same value ranges. Everything from
   PROC CLUSTER onward is the author's own analysis, unmodified: hierarchical
   clustering (PROC CLUSTER/TREE), PCA (PROC PRINCOMP), and factor analysis
   (PROC FACTOR) on the climate indices. */

data climate;
  input Year AO AO_wint AO_summ NPI NPI_spring NPI_winter
        Temp Temp_summ Temp_wint Rain Rain_summ Rain_wint
        Ice Ice_JanJul Ice_OctDec IceCover IceFreeDays;
  datalines;
1990 0.70 0.23 0.48 -1.11 -0.92 -0.97 4.14 3.31 3.91 -4.55 -2.38 -2.72 21.9 15.9 24.9 65.4 142.0
1991 0.45 0.76 -0.04 1.22 1.38 1.09 -1.76 -0.85 -2.25 -3.61 -2.25 -1.47 62.3 68.4 66.9 64.9 217.0
1992 -0.61 -0.56 -0.28 0.47 0.76 0.53 2.64 1.73 1.82 -0.66 -1.10 -0.93 27.1 22.7 29.8 53.7 157.0
1993 -1.45 -1.68 -1.01 0.59 0.68 0.33 2.83 2.16 2.47 9.84 4.22 6.02 67.9 74.8 73.4 44.9 123.0
1994 -0.92 -1.15 -1.21 1.77 2.07 1.62 2.24 2.03 3.48 1.88 0.28 0.62 59.3 54.6 61.0 88.4 160.0
1995 -1.40 -0.90 -1.39 -1.64 -2.00 -1.95 2.02 2.60 1.79 -4.05 -1.86 -1.44 57.0 66.4 64.2 30.7 192.0
1996 0.91 0.95 0.68 0.56 0.25 0.51 0.63 1.54 1.76 -1.05 -0.42 -1.27 83.9 91.3 79.9 71.5 181.0
1997 -1.74 -1.48 -1.70 1.11 1.13 0.71 -0.41 -1.37 0.88 8.18 3.94 4.52 24.1 31.7 33.0 35.6 169.0
1998 -2.15 -1.89 -1.88 -1.49 -1.51 -1.45 -0.88 -0.14 -1.11 -1.82 -0.65 -0.63 34.1 30.3 44.0 72.2 164.0
1999 0.09 -0.29 -0.19 -0.65 -0.58 -0.87 -1.24 -2.10 -0.85 -1.57 0.18 -0.22 25.0 19.8 28.4 43.9 133.0
2000 2.18 2.25 2.15 1.14 1.39 0.89 -2.22 -2.36 -2.45 2.01 1.26 1.55 88.9 80.9 87.0 52.1 206.0
2001 -1.26 -1.57 -1.31 -0.31 -0.49 -0.51 4.39 4.28 5.47 3.25 0.40 2.95 78.5 87.9 87.0 85.2 137.0
2002 -0.07 -0.36 -0.17 -1.77 -1.87 -1.38 -0.88 -0.31 -1.01 1.35 1.45 1.80 58.9 63.3 52.0 49.3 217.0
2003 0.40 0.44 0.65 -1.77 -1.70 -1.77 3.82 3.13 5.20 -3.80 -2.15 -2.09 67.3 62.0 59.7 87.9 145.0
2004 0.47 0.59 0.39 0.33 0.35 0.68 -1.37 -0.94 -2.15 0.94 0.72 0.16 42.1 47.1 33.6 59.8 220.0
2005 2.48 2.05 2.19 -0.94 -0.59 -0.64 4.03 3.77 3.00 7.51 3.41 4.73 89.1 92.2 79.3 83.1 150.0
2006 0.82 1.26 0.45 -1.54 -1.85 -1.50 -0.82 -0.61 -0.17 -1.95 -0.51 -1.64 54.2 62.3 61.1 36.0 162.0
2007 -1.12 -1.62 -0.85 0.55 0.36 0.74 1.41 1.27 -0.06 -3.87 -0.78 -1.51 58.2 64.9 59.9 39.6 133.0
2008 -0.96 -0.56 -0.66 1.44 1.76 1.21 -1.00 -1.79 -0.16 8.26 3.12 5.20 30.8 39.4 38.1 93.5 201.0
2009 1.91 1.43 2.15 -0.67 -0.33 -0.43 3.91 4.53 3.21 6.81 1.94 4.83 80.1 74.5 86.4 59.9 151.0
;
run;

/*1到17變數，跑集群分析 且利用平均法做*/
/* Hierarchical clustering on the 17 climate variables, average linkage */
PROC CLUSTER DATA=climate S STANDARD METHOD=AVERAGE
RMSSTD RSQUARE OUTTREE=TREE;
var  AO	AO_wint	AO_summ	NPI 	NPI_spring 	NPI_winter	Temp 	Temp_summ	Temp_wint	Rain	Rain_summ	Rain_wint	Ice	Ice_JanJul	Ice_OctDec	IceCover	IceFreeDays;
RUN;

PROC TREE DATA=TREE OUT=TREEOUT NCLUSTERS=4;
COPY  AO	AO_wint	AO_summ	NPI 	NPI_spring 	NPI_winter	Temp 	Temp_summ	Temp_wint	Rain	Rain_summ	Rain_wint	Ice	Ice_JanJul	Ice_OctDec	IceCover	IceFreeDays;
RUN;

PROC SORT DATA=TREEOUT; BY CLUSTER;
RUN;

PROC PRINT DATA=TREEOUT;
VAR CLUSTER;
RUN;

PROC MEANS DATA=TREEOUT;
var  AO	AO_wint	AO_summ	NPI 	NPI_spring 	NPI_winter	Temp 	Temp_summ	Temp_wint	Rain	Rain_summ	Rain_wint	Ice	Ice_JanJul	Ice_OctDec	IceCover	IceFreeDays;
By cluster;
output out=means mean=  AO	AO_wint	AO_summ	NPI 	NPI_spring 	NPI_winter	Temp 	Temp_summ	Temp_wint	Rain	Rain_summ	Rain_wint	Ice	Ice_JanJul	Ice_OctDec	IceCover	IceFreeDays;
RUN;

/*PCA*/
/* Principal component analysis on the same 17 climate variables */
proc princomp data=climate out=HW4_1out2;
var  AO	AO_wint	AO_summ	NPI 	NPI_spring 	NPI_winter	Temp 	Temp_summ	Temp_wint	Rain	Rain_summ	Rain_wint	Ice	Ice_JanJul	Ice_OctDec	IceCover	IceFreeDays;
run;

/*每次變數1到17經過主成份分析後所得到穩定結果*/
PROC PRINT DATA=HW4_1out2  ;
VAR PRIN1-PRIN2;
TITLE2 'VALUES OF THE FIRST 2 PRINCIPAL COMPONENT SCORES';
RUN;

/*FA*/
/* Factor analysis (principal factor method), 2 factors, varimax rotation.
   The author's original spells the display options as the abbreviations
   S C EV RES REORDER; this bundle uses the equivalent long forms
   (SIMPLE CORR EIGENVECTORS RESIDUALS REORDER) so the step runs here --
   same requested output, same statistics. */
PROC FACTOR data=climate METHOD=PRINCIPAL SCREE   NFACT=2 ROTATE=VARIMAX SIMPLE CORR EIGENVECTORS RESIDUALS REORDER
   SCORE OUT=SCORES;
var  AO	AO_wint	AO_summ	NPI 	NPI_spring 	NPI_winter	Temp 	Temp_summ	Temp_wint	Rain	Rain_summ	Rain_wint	Ice	Ice_JanJul	Ice_OctDec	IceCover	IceFreeDays;
RUN;

PROC PRINT DATA=SCORES;
VAR FACTOR1-FACTOR2;
RUN;
