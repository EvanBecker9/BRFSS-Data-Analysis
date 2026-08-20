* Adapted from "Evan Becker - BRFSS Code.sas" (EvanBecker9/BRFSS-Data-Analysis);
* Original script read proj.sasdata from a local LIBNAME on the author's machine;
* Here: sample BRFSS-shaped rows (state/sex/age/race/income/binge status coded exactly as in the
* author's own PROC FORMAT block below) are built inline instead of read from the author's local libname.;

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
	*sexvar;
	VALUE sexvarf
	1 = "Male"
	2 = "Female"
	. = "Missing"
	;
	*race;
	VALUE _RACEGR4f
	1 = "White and Non-Hispanic"
	2 = "Black and Non-Hispanic"
	3-4 = "Other and Non-Hispanic"
	5 = "Hispanic"
	. = "Missing"
	;
	*binge drinking status;
	VALUE _rfbing6f
	1 = "No"
	2 = "Yes"
	. = "Don't know/Refused/Missing"
	;

	VALUE INCOME3f
	1-4 = "Less than $25,000"
	5-6 = "$25,000 to <$50,000"
	7-11 = "$50,000 and greater"
	. = "Missing"
	;
	*age;
	VALUE _ageg5yrf
	1-2 = "18-29 years"
	3-6 = "30-49 years"
	7-10 = "50-69 years"
	11-13 = "70 years and older"
	. = "Missing"
	;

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

*******************summarizing/comparing variables by state -- the author's %CATTABLE macro***************************;

%MACRO CATTABLE (VARIABLE, FORMAT, FACTOR);
proc freq data=BRFSS noprint;
table _state*&VARIABLE / chisq sparse outpct out=freqs;
output out=chis chisq;
format &VARIABLE &FORMAT;
run;

data freqs;
length factor $100 response $50;
set freqs;
factor=&FACTOR;
response=put(&VARIABLE, &FORMAT);
if &VARIABLE=. then sort=99;
drop &VARIABLE;
run;

proc sort data=freqs;
by sort;
run;

data freqs;
merge freqs
      chis (keep=p_pchi);
run;

proc append data=freqs base=factors_bystate force;
run;
%MEND;
%CATTABLE(sexvar, sexvarf., "Sex of Respondent");
%CATTABLE(_ageg5yr, _ageg5yrf., "Age (years)");
%CATTABLE(INCOME3, INCOME3f., "Annual Income");
%CATTABLE(_RACEGR4, _RACEGR4f., "Race/Ethnicity of Respondent");
%CATTABLE(_rfbing6, _rfbing6f., "Binge Drinking Status");

*sort to get no responses on the bottom;
PROC SORT DATA = factors_bystate;
BY SORT;
RUN;

*code for the table;
title "Count and Percentage of factors among state";
proc report data=factors_bystate missing;
column ("Factor" factor response) _state,(count pct_row) p_pchi;
define factor   / group " " order=data width=10 ;
define response / group " "  order=data width=10 RIGHT;
define _state   / across " " format=_statef.;
define count    / analysis "Count" ;
define pct_row  / analysis "Percent" format=5.0;
define p_pchi   / analysis "P-value" format=pvalue6.4;
run;
