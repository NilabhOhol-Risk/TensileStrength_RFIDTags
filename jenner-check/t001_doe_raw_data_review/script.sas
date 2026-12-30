title 'Compression Test Experiment';
data compression;
input stress tag reinf tc;
CARDS;
14.746	1	1	1
15.255	1	1	1
15.675	1	1	1
15.647	1	1	1
16.023	1	1	1
11.262	2	1	2
12.760	2	1	2
13.091	2	1	2
13.139	2	1	2
15.210	2	1	2
11.676	3	1	3
13.672	3	1	3
13.573	3	1	3
14.651	3	1	3
20.090	3	1	3
11.616	4	1	4
13.555	4	1	4
12.928	4	1	4
14.320	4	1	4
14.727	4	1	4
9.664	1	2	5
10.570	1	2	5
10.720	1	2	5
10.844	1	2	5
10.705	1	2	5
9.735	2	2	6
9.754	2	2	6
9.578	2	2	6
10.057	2	2	6
9.937	2	2	6
10.058	3	2	7
9.922	3	2	7
9.076	3	2	7
11.389	3	2	7
10.483	3	2	7
9.056	4	2	8
9.539	4	2	8
10.420	4	2	8
10.820	4	2	8
10.805	4	2	8
;

proc print;

label stress = 'Compressive Stress';
label tag = 'Tag modification Levels';
label reinf = 'Reinforcement Type';
label tc = 'Treatment Combination';

/* Raw data Plot*/
/*goptions reset=all;*/
axis1 label=(angle = 90);
axis2 offset=(5,5) minor=none;
symbol1 v=square c=black; symbol2 v=plus c= black;
proc gplot data = compression;
plot stress*tag=reinf / vaxis=axis1 haxis=axis2;
proc univariate data=compression plot; /*box plot*/
var stress;
by tc;

