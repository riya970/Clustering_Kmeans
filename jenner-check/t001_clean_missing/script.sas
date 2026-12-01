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
