/* Checking and Removing the duplicates */

proc sort data=train_data nodupkey;
by id;
run;

/***********************************************
       2.1 Data Merge = Internal + Bureau
***********************************************/

/* proc sql; */
/* create table table_1 as */
/* select * from train_data */
/* where id<=84000; */
/* quit; */
/*  */
/* proc sql; */
/* create table table_2 as */
/* select * from train_data */
/* where id>84000 and id<=168000; */
/* quit; */
/*  */
/* proc sql; */
/* create table table_3 as */
/* select * from train_data */
/* where id>168000 and id<=252000; */
/* quit; */

/************************************************************************************************************
2.2 Deleting insignificant records & variables i.e. variables such as IDs, rows with a high % of null values 
************************************************************************************************************/

data train_data_2;
	set train_data;
	drop id city state;
run;

proc contents data=train_data_2 out=cols noprint;
run;

data _null_;
	set cols nobs=total;
	call symputx('totvar', total);
run;

data train_data_2;
	set train_data_2;
	miss_count=cmiss(of _all_)-1;
run;

data train_data_2;
	set train_data_2;
	if miss_count>round(&totvar/2) then delete;
run;

data train_data_2;
	set train_data_2;
	drop miss_count;
run;

/*********************************************
	 3.1 Encoding Categorical Variables 
**********************************************/

/* Creating separate dataset for categorical variables */

data cat_data(drop =_numeric_);
	set train_data_2;
run;

/* Checking number of unique values in each categorical variable */

ods output nlevels=nunique_var;
proc freq data=cat_data nlevels;
	tables _all_/noprint;
run;

data nunique_var(drop=nmisslevels nlevels);
	set nunique_var;
run;

/* Extracting binary categorical variables */

data binary_var;
	set nunique_var;
	if nnonmisslevels>2 then delete;
run;

/* Saving Dataset */

data binary_encoded_data;
	set train_data_2;
run;

/* Binary Encoding */

%macro calling_binary();
	proc sql noprint;
		select distinct(tablevar) 
		into:cat_var1- 
		from binary_var; 
		select count(distinct(tablevar)) 
		into:max_itr
		from binary_var;
	quit;
	data _null_;
		%do i=1 %to &max_itr;
			proc sql noprint; 
				select distinct(&&&cat_var&i) into:value1- from binary_encoded_data where &&&cat_var&i <>""; 
				select count(distinct(&&&cat_var&i)) into:mx from binary_encoded_data; 
			quit; 
			data binary_encoded_data; 
				set binary_encoded_data; 
				%do j=1 %to &mx; 
					if &&&cat_var&i="&&&value&j" then &&&cat_var&i=&j-1;
				%end; 
			run;
		%end;
	run;
%mend;

%calling_binary();
