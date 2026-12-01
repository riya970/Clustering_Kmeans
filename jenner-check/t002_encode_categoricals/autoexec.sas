/* cap input rows for the captured run */
options obs=100;

/* stand-in for the proc import of raw_data.csv: a small inline sample with the same columns */
data train_data;
	infile datalines;
	input id income age experience married :$8. house_ownership :$14. car_ownership :$3. profession :$10. city :$8. state :$8. current_job_yrs current_house_yrs risk_flag;
	rename age=Age experience=Experience current_job_yrs=Current_Job_yrs current_house_yrs=Current_House_yrs;
	if id=5 then profession="";
	datalines;
1 5533012 30 12 single rented yes Doctor City1 State1 9 10 0
2 729072 26 13 married rented yes Engineer City2 State2 8 13 0
3 2177052 35 20 single norent_noown no Engineer City3 State3 3 10 0
4 4958837 47 4 single norent_noown no Chef City4 State0 13 11 0
5 3251952 44 3 single norent_noown yes Chef City0 State1 3 13 1
6 5370514 50 18 married owned no Artist City1 State2 12 11 0
7 1473299 57 9 married owned no Doctor City2 State3 9 10 0
8 8688807 47 5 married rented no Teacher City3 State0 0 10 1
9 5806306 65 11 married norent_noown no Engineer City4 State1 13 10 1
10 8054050 65 2 single norent_noown no Pilot City0 State2 9 13 1
11 6572506 63 11 single owned no Artist City1 State3 9 10 1
12 1089091 34 9 single norent_noown yes Teacher City2 State0 6 13 0
13 2891163 49 12 married rented no Clerk City3 State1 8 12 1
14 6119181 64 12 single rented yes Artist City4 State2 2 11 0
15 302384 52 18 single owned no Engineer City0 State3 2 13 1
16 5445416 29 16 single owned no Teacher City1 State0 6 13 0
17 8178612 61 12 single rented yes Artist City2 State1 7 11 0
18 5805153 59 1 single rented yes Chef City3 State2 1 12 0
19 1279699 34 19 married rented no Doctor City4 State3 9 12 1
20 2160950 28 15 married owned no Doctor City0 State0 1 11 0
21 5848475 68 8 married norent_noown yes Chef City1 State1 0 11 1
22 2559582 65 17 single norent_noown no Pilot City2 State2 13 10 1
23 8797256 44 5 married rented no Pilot City3 State3 3 14 0
24 4116258 46 7 single norent_noown no Doctor City4 State0 11 10 0
25 4787865 51 8 single norent_noown no Teacher City0 State1 12 12 1
26 1451205 35 3 single owned yes Doctor City1 State2 3 13 0
27 8144229 62 11 single norent_noown yes Teacher City2 State3 12 11 1
28 3095097 48 20 married rented no Teacher City3 State0 6 10 0
29 2952188 29 0 single norent_noown no Clerk City4 State1 10 11 1
30 5978862 30 17 single rented yes Clerk City0 State2 11 10 0
4 4958837 47 4 single norent_noown no Chef City4 State0 13 11 0
;
run;
