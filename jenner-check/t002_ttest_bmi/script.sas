* Adapted from "Evan Becker - BRFSS Code.sas" (EvanBecker9/BRFSS-Data-Analysis);
* Original script read proj.sasdata from a local LIBNAME on the author's machine;
* Here: sample BRFSS-shaped rows are built inline instead of read from the author's local libname.
* This bundle exercises the author's continuous-BMI-by-state comparison block (PROC TTEST + PROC MEANS
* + PROC REPORT), unmodified aside from the input source.;

DATA work.sasdata;
	INPUT _STATE SEXVAR _AGEG5YR _RACEGR4 INCOME3 _RFBING6 _BMI5 _BMI5CAT SMOKE100 ASTHMA3;
	DATALINES;
4 1 2 1 7 1 2450 2 2 2
4 2 4 1 8 2 3100 3 1 1
4 1 6 2 5 1 2780 2 2 2
4 2 8 1 9 2 2600 2 1 2
4 1 10 5 3 1 3400 4 2 1
4 2 12 3 4 2 2900 3 1 1
4 1 3 1 11 1 2200 1 2 2
4 2 5 1 6 2 3050 3 2 2
4 1 7 4 2 1 2750 2 1 1
4 2 9 1 10 2 3300 4 2 2
40 1 2 1 1 2 2550 2 2 1
40 2 4 2 7 1 2900 3 1 2
40 1 6 1 8 2 3150 3 2 1
40 2 8 1 3 1 2650 2 1 1
40 1 10 3 5 2 3500 4 2 2
40 2 12 1 4 1 2850 2 1 1
40 1 3 4 9 2 2400 1 2 2
40 2 5 1 6 1 3000 3 2 1
40 1 7 2 2 2 2700 2 1 2
40 2 9 1 11 1 3250 4 2 1
4 1 14 9 77 9 . . 7 7
40 2 13 5 99 1 3400 4 1 1
4 2 11 1 10 2 2500 2 2 2
40 1 1 1 6 1 2650 2 1 1
4 1 4 2 7 2 3050 3 2 2
40 2 6 1 5 1 2800 3 1 1
4 2 8 3 3 2 2450 2 2 1
40 1 10 1 8 1 3150 3 1 2
4 1 2 4 4 2 2700 2 2 2
40 2 12 1 9 1 2950 3 1 1
;
RUN;

PROC FORMAT;
	VALUE _statef
	4 = "Arizona/(n=10185)"
	40 = "Oklahoma/(n=5775)"
	;
RUN;

*accounting for don't knows or not sures -- same recoding as the source script;
DATA BRFSS;
SET work.sasdata;
	IF _AGEG5YR = 14 THEN _AGEG5YR = .;
	IF _RACEGR4 = 9 THEN _RACEGR4 = .;
	IF INCOME3 IN (77 99) THEN INCOME3 = .;
	IF _RFBING6 = 9 THEN _RFBING6 = .;
	IF SMOKE100 IN (7 9) THEN SMOKE100 = .;
	IF ASTHMA3 IN (7 9) THEN ASTHMA3 = .;

	BMI = _BMI5 / 100;

KEEP _STATE SEXVAR _AGEG5YR _RACEGR4 INCOME3 _RFBING6 _BMI5 _BMI5CAT SMOKE100 ASTHMA3 BMI;

RUN;

*Continous BMI variable comparison by state -- the author's own block;
**** BMI ****;
PROC TTEST DATA=BRFSS;
	CLASS _state;
	VAR BMI;
	ODS OUTPUT ttests=ttest;
RUN;

*unequal variance;
PROC MEANS DATA=BRFSS NOPRINT NWAY;
	CLASS _state;
	VAR BMI;
	OUTPUT OUT=stats
  	MEDIAN=median
   	P25=p25
   	P75=p75
   	MEAN=mean
   	STD=std ;
RUN;

DATA stats;
	LENGTH factor $100;
	MERGE stats
          ttest (where=(variances="Unequal"));
	factor="Body Mass Index (kg/m2)";
RUN;

PROC APPEND DATA=stats BASE=factors_continuous_bystate FORCE;
RUN;

*table code;
PROC REPORT DATA=factors_continuous_bystate;
COLUMN factor _state,(median p25 p75 mean std) probt;
DEFINE factor / GROUP "Factor";
DEFINE _state  / ACROSS " " FORMAT=_statef.;
DEFINE median / ANALYSIS "Median" FORMAT=5.2;
DEFINE p25    / ANALYSIS "P25" FORMAT=5.2;
DEFINE p75    / ANALYSIS "P75" FORMAT=5.2;
DEFINE mean   / ANALYSIS "Mean" FORMAT=5.2;
DEFINE std    / ANALYSIS "STD" FORMAT=5.2;
DEFINE probt  / ANALYSIS "P-value/(t-test)" FORMAT=pvalue6.4;
RUN;
