/* Stand-in for the PROC IMPORT of the Excel sheet: first 16 states per race group from GraduationRates */
DATA WORK.GRADUATION;
length State $ 16 Race $ 2 Region $ 9;
infile datalines;
input State $ GradRate Race $ Region $ Spending;
datalines;
ALABAMA 75.9 AI South 10210
ALASKA 55.8 AI West 17951
ARIZONA 66.2 AI West 9319
ARKANSAS 65.8 AI South 10978
CALIFORNIA 75.1 AI West 10933
COLORADO 62.1 AI West 10778
CONNECTICUT 61.3 AI NorthEast 17611
DELAWARE 96.3 AI South 14329
DISTRICT_OF_COLUMBIA 100.0 AI South 24358
FLORIDA 78.1 AI South 10491
GEORGIA 100.0 AI South 10704
HAWAII 67.5 AI West 12896
IDAHO 56.7 AI West 8234
ILLINOIS 82.1 AI MidWest 13403
INDIANA 75.5 AI MidWest 10845
IOWA 68.5 AI MidWest 11647
ALABAMA 91.7 A South 10210
ALASKA 71.9 A West 17951
ARIZONA 95.8 A West 9319
ARKANSAS 85.7 A South 10978
CALIFORNIA 90.1 A West 10933
COLORADO 97.4 A West 10778
CONNECTICUT 88.5 A NorthEast 17611
DELAWARE 100.0 A South 14329
DISTRICT_OF_COLUMBIA 79.3 A South 24358
FLORIDA 92.5 A South 10491
GEORGIA 92.3 A South 10704
HAWAII 77.0 A West 12896
IDAHO 97.5 A West 8234
ILLINOIS 97.1 A MidWest 13403
INDIANA 95.2 A MidWest 10845
IOWA 87.3 A MidWest 11647
ALABAMA 65.4 B South 10210
ALASKA 61.3 B West 17951
ARIZONA 81.0 B West 9319
ARKANSAS 67.6 B South 10978
CALIFORNIA 65.4 B West 10933
COLORADO 75.9 B West 10778
CONNECTICUT 63.5 B NorthEast 17611
DELAWARE 68.2 B South 14329
DISTRICT_OF_COLUMBIA 59.0 B South 24358
FLORIDA 63.6 B South 10491
GEORGIA 62.9 B South 10704
HAWAII 67.3 B West 12896
IDAHO 75.0 B West 8234
ILLINOIS 68.7 B MidWest 13403
INDIANA 61.6 B MidWest 10845
IOWA 60.7 B MidWest 11647
ALABAMA 66.5 H South 10210
ALASKA 85.8 H West 17951
ARIZONA 70.6 H West 9319
ARKANSAS 77.0 H South 10978
CALIFORNIA 71.7 H West 10933
COLORADO 65.9 H West 10778
CONNECTICUT 55.5 H NorthEast 17611
DELAWARE 67.3 H South 14329
DISTRICT_OF_COLUMBIA 58.5 H South 24358
FLORIDA 71.1 H South 10491
GEORGIA 66.3 H South 10704
HAWAII 72.4 H West 12896
IDAHO 80.4 H West 8234
ILLINOIS 76.0 H MidWest 13403
INDIANA 71.8 H MidWest 10845
IOWA 86.3 H MidWest 11647
ALABAMA 75.8 W South 10210
ALASKA 78.4 W West 17951
ARIZONA 76.5 W West 9319
ARKANSAS 75.8 W South 10978
CALIFORNIA 83.9 W West 10933
COLORADO 85.4 W West 10778
CONNECTICUT 81.8 W NorthEast 17611
DELAWARE 79.9 W South 14329
DISTRICT_OF_COLUMBIA 87.8 W South 24358
FLORIDA 72.3 W South 10491
GEORGIA 74.6 W South 10704
HAWAII 71.0 W West 12896
IDAHO 85.0 W West 8234
ILLINOIS 88.1 W MidWest 13403
INDIANA 79.1 W MidWest 10845
IOWA 88.5 W MidWest 11647
;
run;

PROC PRINT DATA = graduation;
run;

/*Question 1
ANOVA test to see if there are differences in the graduation rate between races*/
PROC ANOVA DATA = graduation;
class race;
model GradRate = race;
means race / tukey hovtest = levene;
RUN;

/*Failed Levene's test, so we use log transformation*/
DATA GraduationT;
Set Graduation;
logGrad = log (GradRate);
sqGrad = GradRate**2;
sqrtGrad = sqrt (GradRate);
expGrad = exp (GradRate);
RUN;

PROC ANOVA DATA = GraduationT;
class race;
model logGrad= race;
means race / tukey hovtest = levene;
RUN;

/*Question 2: Differences in graduation rates by race and by region*/
/*interaction effect*/
proc glm data = GraduationT;
class Region race;
model GradRate = region*race/ ss1 ss2 ss3 ss4;
run;

/*race as first main factor*/
proc glm data = GraduationT;
class region race;
model GradRate= race region race*region/ ss1 ss2 ss3 ss4;
run;
lsmeans race / pdiff = all adjust = tukey;
run;

ods graphics on;
proc glm data = GraduationT plot = meanplot (cl);
class race region;
model GradRate= race region race*region;
lsmeans race / pdiff = all adjust = tukey;
run;
ods graphics off;

/*region as first main factor*/
proc glm data = Graduation;
class region race;
model GradRate= region race race*region/ ss1 ss2 ss3 ss4;
run;
lsmeans region/ pdiff = all adjust = tukey;
run;

ods graphics on;
proc format;
value region
1 = 'Northeast'
2 = 'Midwest'
3 = 'South'
4 = 'West'
;
proc glm data = Graduation plot = meanplot (cl);
class region race;
model GradRate= region race race*region;
lsmeans region / pdiff = all adjust = tukey;
run;
ods graphics off;



