* Adapted from "Evan Becker - BRFSS Code.sas" (EvanBecker9/BRFSS-Data-Analysis);
* Original script read proj.sasdata from a local LIBNAME on the author's machine;
* Here: sample BRFSS-shaped rows are built inline instead of read from the author's local libname.
* This bundle exercises the author's Figure-1 bar chart block (PROC FREQ + PROC SGPLOT), unmodified
* aside from the input source.;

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
	*7 and 9 need to be mapped to .;
	VALUE ASTHMA3f
	1 = "Diagnosed with Asthma"
	2 = "Not Diagnosed with Asthma"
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

*percent of people who had asthma by state group -- the author's Figure 1 block;
PROC FREQ DATA = BRFSS NOPRINT;
TABLES _STATE*ASTHMA3/ NOCOL NOPERCENT out = state_data OUTPCT;
FORMAT _STATE _STATEf. ASTHMA3 ASTHMA3f.;
RUN;
DATA state_data;
SET state_data;
ROW = round(PCT_ROW);
RUN;

TITLE "Figure 1: Prevelance of respondents reporting asthma diagnosis by state of residence, 2022 Behavioral Risk Factor Surveillance System (BRFSS), Survey From Arizona and Oklahoma";
PROC SGPLOT DATA = state_data NOAUTOLEGEND;
VBAR _STATE / GROUP=ASTHMA3 RESPONSE=ROW DATALABEL DATALABELATTRS=(SIZE=10) FILLATTRS=(color=salmon);
	WHERE ASTHMA3 = 1;
	YAXIS LABEL = "Prevelance (%) of Respondents Who Have Had Asthma" min = 0 max = 100;
FORMAT _STATE _STATEf.;
RUN;
