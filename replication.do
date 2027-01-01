********************************************************************************
*** Coup Agency and Prospects for Democracy - Online Appendix ******************
********************************************************************************


*********************************
*** Version 22/08/2021 **********
*********************************
*** Author: Kevin Koehler *******
*** k.koehler@fsw.leidenuniv.nl *
*********************************

********************************************************************************
*** Tables OA1.1 and OA1.2
********************************************************************************

****************************************
*** Merging in Thyne and Powell data ***
****************************************

*** Get data from https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/RYPUEF

use "http://militarycoups.org/ISQ_rep.dta", clear
rename cowcode ccode 
tsset ccode year /* setting time series structure */
tsfill, full /* filling in all missing country-years */
*** Successful combat-officer coup var
gen c_success=1 if combat1==1 & successful1==1 /* 1 if agency is combat and coup is successful */
*** Failed combat-officer coup var
gen c_failure=1 if combat1==1 & successful1==0 /* 1 if agency is combat and coup failed */
replace c_failure=0 if combat2==1 & successful2==1 /* prior failed coup is diregarded if successful coup of same category later in year */
replace c_failure=0 if combat3==1 & successful3==1 /* prior failed coup is diregarded if successful coup of same category later in year */
*** Any combat officer coup var
gen c_any=1 if combat1==1 /* 1 if agency is combat */
replace c_any=1 if combat2==1 /* 1 if agency is combat */
replace c_any=1 if combat3==1 /* 1 if agency is combat */
*** Successful elite-officer coup var
gen e_success=1 if combat1==0 & successful1==1 /* 1 if agency is elite and coup is successful */
*** Failed elite-officer coup var 
gen e_failure=1 if combat1==0 & successful1==0 /* 1 if agency is senior and coup failed */
replace e_failure=0 if combat2==0 & successful2==1 /* prior failed coup is diregarded if successful coup of same category later in year */
replace e_failure=0 if combat3==0 & successful3==1 /* prior failed coup is diregarded if successful coup of same category later in year */
*** Any elite-officer coup var
gen e_any=1 if combat1==0  /* 1 if agency is senior */
replace e_any=0 if combat2==1 /* prior senior coup disregarded if combat coup later in same year */
replace e_any=1 if combat3==0 /* prior senior coup reinstated if last coup in same year is senior */
*** replacing missing values with 0
replace c_success=0 if c_success==.
replace c_failure=0 if c_failure==.
replace c_any=0 if c_any==.
replace e_success=0 if e_success==.
replace e_failure=0 if e_failure==.
replace e_any=0 if e_any==.
sort ccode year
save CAM_temp.dta, replace
use thyne_powell_FPA2013_repdata.dta, clear
sort ccode year
merge ccode year using CAM_temp.dta
drop _merge

*************************
*** Corrections to TP ***
*************************

***Coups added because they are in Powell & Thyne 2011, but not in Thyne Powell 2016

***Algeria 1992***
replace coup_any=1 if ccode==615 & year==1992
replace coup_any=1 if ccode==615 & year==1993
replace coup_any=1 if ccode==615 & year==1994
replace coup_success=1 if ccode==615 & year==1992
replace coup_success=1 if ccode==615 & year==1993
replace coup_success=1 if ccode==615 & year==1994
***Central African Republic 1976***
replace coup_any=1 if ccode==482 & year==1976
replace coup_any=1 if ccode==482 & year==1977
replace coup_any=1 if ccode==482 & year==1978
replace coup_failed=1 if ccode==482 & year==1976
replace coup_failed=1 if ccode==482 & year==1977
replace coup_failed=1 if ccode==482 & year==1978
***Central African Republic 1965 (was coded 1, but not in list)***
replace coup_any=0 if ccode==482 & year==1965
replace coup_success=0 if ccode==482 & year==1965

***Years added because the coup was coded, but not properly extended
replace coup_any=1 if ccode==950 & year==2001
replace coup_any=1 if ccode==950 & year==2002
replace coup_success=1 if ccode==950 & year==2001
replace coup_success=1 if ccode==950 & year==2002
replace coup_any=1 if ccode==475 & year==1984
replace coup_success=1 if ccode==475 & year==1984
replace coup_any=1 if ccode==365 & year==1992
replace coup_failed=1 if ccode==365 & year==1992
replace coup_any=1 if ccode==365 & year==1993
replace coup_failed=1 if ccode==365 & year==1993
replace coup_any=1 if ccode==42 & year==1966
replace coup_success=1 if ccode==42 & year==1966
replace coup_any=1 if ccode==42 & year==1967
replace coup_success=1 if ccode==42 & year==1967

****************
*** Analysis ***
****************

label var c_success "Successful combat-officer coup"
label var e_success "Successful elite-officer coup"
label var coup_success "Successful coup"
label var c_failure "Failed combat-officer coup"
label var e_failure "Failed elite-officer coup"
label var coup_failed "Failed coup"
label var c_any "Any combat-officer coup"
label var e_any "Any elite-officer coup"
label var coup_any "Any coup"
label var gdppc "GDP/capita (log)"

*** Thyne & Powell (2016) model with all coups (Table OA1.1)********************
*** (OA1.1, model 1) 
set more off
logit dem ///
coup_a ///
prev_dem ///
colbrit ///
ind ///
cold ///
gdppc ///
chgdppc ///
time ///
time2 ///
time3, ///
nolog or
est store oa1_1_m1

*** Elite officer coups
*** (OA1.1, model 2) 
logit dem ///
e_any ///
prev_dem ///
colbrit ///
ind ///
cold ///
gdppc ///
chgdppc ///
time ///
time2 ///
time3, ///
nolog or
est store oa1_1_m2

*** Combat officer coups
*** (OA1.1, model 3) 
logit dem ///
c_any ///
prev_dem ///
colbrit ///
ind ///
cold ///
gdppc ///
chgdppc ///
time ///
time2 ///
time3, ///
nolog or
est store oa1_1_m3

***Table OA1.1: 
esttab oa1_1_m1 oa1_1_m2 oa1_1_m3 ///
using oa1_1.csv, ///
title("Any coup") ///
replace ///
mtitle("All" "Elite" ///
"Combat") /// 
compress nogap ///
label ///
scalars("chi2 $\chi^2$" "p Prob $> \chi^2$") ///
sfmt(%8.3f) ///
se(%8.3f) ///
b(%8.3f) ///
star(* 0.10 ** 0.05 *** 0.01) ///
eform

********************************************************************************
*** Preparing CAM data for merge with DFGW data ******************************** 
*** CAM data need to be in list format (i.e. one entry per event) **************
********************************************************************************	
use "http://militarycoups.org/ISQ_rep.dta", clear
keep if coup1==1
reshape long combat successful date, i(cowcode year) 
drop if _j==1 & coup1!=1
drop if _j==2 & coup2!=1
drop if _j==3 & coup3!=1
drop if _j==4 & coup4!=1
keep cowcode year combat date successful
sort cowcode date
save CAM_list.dta, replace

********************************************************************************
*** Code adapted from Are coups good for democracy?  Replication files *********
********************************************************************************
* GWF data from https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/3IC00L
set more off
use GWFtscs2015, clear
sort cow year
merge cow year using leader  /* this data contains on leader name, duration */
tab _merge
rename _merge merge1
sort cow year
save temp, replace
	
*** Coups  
global cut = 1
insheet using http://www.uky.edu/~clthyn2/coup_data/powell_thyne_coups_final.txt, clear
rename ccode cowcode
rename country pt_country
* 1st coup in Yemen (ccode=680) 1968 is South Yemen but the second coup in August is actually in N/All-Yemen *
recode cow (679=678)
recode cow (680=678) if year==1968 & month==8
gen  p = "/"
egen d = concat(day p month p year)
gen date  = date(d, "DMY")
gen coupA = coup==1 /* creates variable coupA with all PT attempts */
gen coupS = coup==2 /* creates variable coupS with all PT successes */
drop p d
sort cow year
merge cow year using GWFtscs2015
gen enddate = date(gwf_enddate, "DMY")
tab _merge 
drop _merge
* no coups in Oman or East Germany *
recode coup* (.=0)  /* recodes missing values in coupA and coupS to 0 */
gen gwf_endmonth = month(enddate)
gen gwf_endday = day(enddate)
		
********************************************************************************
*** Merge in CAM_list **********************************************************
********************************************************************************
sort cowcode date
merge cowcode date using CAM_list.dta
tab _merge /*There are 55 coups which are not in their list*/
rename _merge mergeCAM
gen coupSE=1 if combat==0  /*any elite coup*/
gen coupJU=1 if combat==1  /*any combat coup*/
recode coupSE (.=0)
recode coupJU (.=0)

********************************************************************************
*** Preparing data *************************************************************
********************************************************************************

* drop coups that occur in same calendar year as collapse but in a later month *
recode coup* (1=0) (2=0) if gwf_endmonth< month & gwf_fail==1 
* list coups in PT that occur in same month as GWF regime collapse *
list gwf_case gwf_fail_type year month day coupA coupS gwf_enddate if gwf_fail==1 & coup~=0 & coup~=.& gwf_endmonth==month, noobs clean
* window around GWF regime collapse event *
gen hi = gwf_endday + $cut
gen lo = gwf_endday - $cut
* drop coups that occur in same calendar year & month but later in the month *
list gwf_case gwf_fail_type year month day coupA coupS gwf_enddate if gwf_endmonth==month & gwf_fail==1 & day>(gwf_endday + $cut )
recode coup* (1=0) (2=0) if gwf_endmonth==month & gwf_fail==1 & day>(gwf_endday + $cut)
* list coup in same month but before regime collapse event *
list gwf_case gwf_fail_type year month day coupA coupS gwf_enddate if gwf_fail==1 & coup~=0 & coup~=. & gwf_endmonth==month & day<lo, noobs clean
* flag coups that are the same event as regime collapse
list gwf_case gwf_fail_type year month day coupA coupS gwf_enddate if gwf_fail==1 & coup~=0 & coup~=.& gwf_endmonth==month & day<=(gwf_endday + $cut ), noobs clean
gen same_event = (gwf_endmonth==month) & (day>=lo & day<=hi) &  gwf_fail==1 & coup~=0 & coup~=.
tab same
					
* create a set of coup variables that exclude regime collapse coups *
local c = "coup coupA coupS coupSE coupJU"
foreach l of local c {
	gen n`l' = `l'
	replace n`l' = 0 if same==1
}
* Monthly *
egen sumsame = sum(same), by(cow month year)
tab same sumsame,m  /* these are all the same months */
drop sumsame
egen sumcoup = sum(coup), by(cow month year)
gen anycoup = sumcoup>0 if sumcoup~=.
egen sumcoupA = sum(coupA), by(cow month year)
gen anycoupA = sumcoupA>0 if sumcoup~=.
egen sumcoupS = sum(coupS), by(cow month year)
gen anycoupS = sumcoupS>0 if sumcoup~=.
egen sumcoupSE = sum(coupSE), by(cow month year)
gen anycoupSE = sumcoupSE>0 if sumcoup~=.
egen sumcoupJU = sum(coupJU), by(cow month year)
gen anycoupJU = sumcoupJU>0 if sumcoup~=.
egen nsumcoup = sum(ncoup), by(cow month year)
gen nanycoup = nsumcoup>0 if nsumcoup~=.
egen nsumcoupA = sum(ncoupA), by(cow month year)
gen nanycoupA = nsumcoupA>0 if nsumcoup~=.
egen nsumcoupS = sum(ncoupS), by(cow month year)
gen nanycoupS = nsumcoupS>0 if nsumcoup~=.
egen nsumcoupSE = sum(ncoupSE), by(cow month year)
gen nanycoupSE = nsumcoupSE>0 if nsumcoup~=.
egen nsumcoupJU = sum(ncoupJU), by(cow month year)
gen nanycoupJU = nsumcoupJU>0 if nsumcoup~=.
egen tag = tag(cow month year)
keep if tag==1
keep cow month year sum* any* nsum* nany* pt_country same gwf_enddate
sort cow year month

*Yearly* 
local var  = "sumcoup anycoup sumcoupA anycoupA sumcoupS anycoupS sumcoupSE anycoupSE sumcoupJU anycoupJU nsumcoup nanycoup nsumcoupA nanycoupA nsumcoupS nanycoupS nsumcoupSE nanycoupSE nsumcoupJU nanycoupJU"
foreach l of local var {
	rename `l' x`l'
}
egen sumsame = sum(same), by(cow year)
tab same sumsame
recode sumsame (1=0) if same==0 /* these are years where a coup occurs some month prior to regime collapse */
egen sumcoup = sum(xsumcoup), by(cow year)
gen anycoup = sumcoup>0 if sumcoup~=.
egen sumcoupA = sum(xsumcoupA), by(cow year)
gen anycoupA = sumcoupA>0 if sumcoup~=.
egen sumcoupS = sum(xsumcoupS), by(cow year)
gen anycoupS = sumcoupS>0 if sumcoup~=.
egen sumcoupSE = sum(xsumcoupSE), by(cow year)
gen anycoupSE = sumcoupSE>0 if sumcoup~=.
egen sumcoupJU = sum(xsumcoupJU), by(cow year)
gen anycoupJU = sumcoupJU>0 if sumcoup~=.
egen nsumcoup = sum(xnsumcoup), by(cow year)
gen nanycoup = nsumcoup>0 if nsumcoup~=.
egen nsumcoupA = sum(xnsumcoupA), by(cow year)
gen nanycoupA = nsumcoupA>0 if nsumcoup~=.
egen nsumcoupS = sum(xnsumcoupS), by(cow year)
gen nanycoupS = nsumcoupS>0 if nsumcoup~=.
egen nsumcoupSE = sum(xnsumcoupSE), by(cow year)
gen nanycoupSE = nsumcoupSE>0 if nsumcoup~=.
egen nsumcoupJU = sum(xnsumcoupJU), by(cow year)
gen nanycoupJU = nsumcoupJU>0 if nsumcoup~=.
drop same
rename sumsame same_event
egen tag = tag(cow year)
keep if tag==1
keep cow year sum* any* nsum* nany* pt_country same
local var  = "sumcoup anycoup sumcoupA anycoupA sumcoupS anycoupS sumcoupSE anycoupSE sumcoupJU anycoupJU nsumcoup nanycoup nsumcoupA nanycoupA nsumcoupS nanycoupS nsumcoupSE nanycoupSE nsumcoupJU nanycoupJU"
foreach l of local var {
	rename `l' pt_`l'
}
sort cow year

merge cow year using temp
tab _merge 
rename _merge merge2
recode pt_sum* pt_any* pt_n* same (.=0) if year>1949

* Variable construction *
gen gdem = gwf_fail_subs==1 if gwf_fail_subs~=.
replace gdem =1 if (cow==365 & year==1991) | (cow==265 & year==1990)
gen gdict = gwf_fail_subs>1 if gwf_fail_subs~=.
replace gdict =0 if (cow==365 & year==1991) | (cow==265 & year==1990)
		
gen period = year<=1955
replace period=2 if year<=1960 & year>1955
replace period=3 if year<=1965 & year>1960
replace period=4 if year<=1970 & year>1965
replace period=5 if year<=1975 & year>1970
replace period=6 if year<=1980 & year>1975
replace period=7 if year<=1985 & year>1980
replace period=8 if year<=1990 & year>1985
replace period=9 if year<=1995 & year>1990
replace period=10 if year<=2000 & year>1995
replace period=11 if year<=2005 & year>2000
replace period=12 if year<=2010 & year>2005
replace period=13 if year>2010

gen gtime = gwf_duration
replace gtime = gtime-63 if cow==530 & gtime>90 /*Ethiopia monarchy begin in 1918*/
replace gtime = gtime-38 if cow==550 & gtime>30 /*SAfrica NP begin in 1948*/
replace gtime = gtime-177 if cow==698 & gtime>200 /*Oman monarchy begin in 1918*/
replace gtime = gtime-100 if cow==530 & gtime>99 /*Nepal monarchy begin in 1946*/
gen gtime2 = gtime^2
gen gtime3 = gtime^3
gen ld  = ln(ldr_duration)  /* only from 1950-2010 */
gen gmfail = gdem
recode gmfail (0=-1) if gdict==1
tsset cow year
recode gwf_fail_type (5=3) if gwf_case=="Argentina 55-58" & year==1958  /* this is an election, not a coup */
	
* All coup events* 
tssmooth ma coupMA_ma = pt_anycoup, window(2 1 0)  /* this marks any coup event in current year (prior to regime collapse or at regime collapse) and prior two years */
gen coupMA = coupMA_ma>0 if coupMA_ma~=.
tssmooth ma coupMS_ma = pt_anycoupS, window(2 1 0)  /* this marks any successful coup event in current year (prior to regime collapse or at regime collapse) and prior two years */
gen coupMS = coupMS_ma>0 if coupMS_ma~=.	
tssmooth ma coupMSE_ma = pt_anycoupSE, window(2 1 0)  /* this marks any senior coup event in current year (prior to regime collapse or at regime collapse) and prior two years */
gen coupMSE = coupMSE_ma>0 if coupMSE_ma~=.
tssmooth ma coupMJU_ma = pt_anycoupJU, window(2 1 0)  /* this marks any junior coup event in current year (prior to regime collapse or at regime collapse) and prior two years */
gen coupMJU = coupMJU_ma>0 if coupMJU_ma~=.
* Coup events excluding regime collapse events *
tssmooth ma ncoupMA_ma = pt_nanycoup, window(2 1 0)  /* this marks any coup event in current year (prior to regime collapse or at regime collapse) and prior two years */
gen ncoupMA = ncoupMA_ma>0 if ncoupMA_ma~=.
tssmooth ma ncoupMS_ma = pt_nanycoupS, window(2 1 0)  /* this marks any successful coup event in current year (prior to regime collapse or at regime collapse) and prior two years */
gen ncoupMS = ncoupMS_ma>0 if ncoupMS_ma~=.
tssmooth ma ncoupMSE_ma = pt_nanycoupSE, window(2 1 0)  /* this marks any senior coup event in current year (prior to regime collapse or at regime collapse) and prior two years */
gen ncoupMSE = ncoupMSE_ma>0 if ncoupMSE_ma~=.
tssmooth ma ncoupMJU_ma = pt_nanycoupJU, window(2 1 0)  /* this marks any junior coup event in current year (prior to regime collapse or at regime collapse) and prior two years */
gen ncoupMJU = ncoupMJU_ma>0 if ncoupMJU_ma~=.
recode same (1=0) if ncoupMA==1
		
* cold war and post-cold war coups *
drop if year<1950
local i = "coupMA coupMS ncoupMS ncoupMA coupMSE ncoupMSE coupMJU ncoupMJU"
foreach t of local i {
	gen pcw`t' = `t'
	replace pcw`t'=0 if year<1990
	gen cw`t' = `t'
	replace cw`t'=0 if year>1989
}
tsset cow year
sort cow year		
save temp2015, replace

********************************************
*** DFWG ****
********************************************
set more off
capture gen cwcoup_all=.
capture gen pcwcoup_all=.
label var cwcoup_all "All coups"
label var pcwcoup_all "All coups"
		
replace cwcoup_all=cwcoupMA
replace pcwcoup_all=pcwcoupMA
reg gdem i.case i.year gtime* ld cwcoup_all pcwcoup_all  if gdict==0, cluster(caseid)
est store oa2_m1

replace cwcoup_all=cwcoupMSE
replace pcwcoup_all=pcwcoupMSE
reg gdem i.case i.year gtime* ld cwcoup_all pcwcoup_all if gdict==0, cluster(caseid)
est store oa2_m2
		
replace cwcoup_all=cwcoupMJU
replace pcwcoup_all=pcwcoupMJU
reg gdem i.case i.year gtime* ld cwcoup_all pcwcoup_all if gdict==0, cluster(caseid)
est store oa2_m3

*** Table OA2
esttab oa2_m1 oa2_m2 oa2_m3 ///
using oa2.csv, ///
title("Any coup") ///
replace ///
mtitle("All" "Elite" ///
"Combat") /// 
compress nogap ///
drop(gtime* *caseid *year) ///
order(cwcoup_all pcwcoup_all ld) ///
label ///
scalars("r2 $Rsq") ///
sfmt(%8.3f) ///
se(%8.3f) ///
b(%8.3f) ///
star(* 0.10 ** 0.05 *** 0.01) 

********************************************************************************
*** Marinov & Goemans **********************************************************
*** Code adapted from Marinov & Goemans do-file ********************************
********************************************************************************
*** Data from https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/YEFKSE
use "goemansmarinovbjps_rep.dta", clear
*** checks
set more off
assert ccode!=. if year>=1945
drop if ccode==.
sort ccode year
tsset ccode year
*	Random comments
*	no aid data for Trinidad_and_Tobago/Morocco/Taiwan
* 	Correcting this to refect an update in June 08
*	Changing exit code to 3 (from 8): 
*	FJI-2000-1  950 FJI Bainimarama  29/05/2000  14/07/2000 
replace exitcode="4 0 3" if country=="Fiji" & year==2000
*	ALL VARS will be generated at the start:
gen el=(length(electionid)>0 & length(electionid)<1000 )
label var el "election"
move el electionid
*	N  of countries holding reg elections									
*	EL_N
*	First, we will generate a var with number of election rounds held in country in year
*	because electionid conists of 16 chars for each election round help, can divide its length to get the n of rounds in each year
gen el_n=int(length(electionid)/16)
label var el_n "number of elections held by cry in year"
move el_n el
*	EL_RCI
*	Elections, type and who holds:														
*	regimes where elections have NOT been suspended - reverse q1 so that interpretation is more intuitive														
replace bq1=1-bq1
label var bq1 "=1-bq1, ele have not been suspended"
gen el_rci = 1 if el==1 & bq3==1 & bq4==1 & bq5==1 & bq20==1
gen ellast = l1.el_rci
replace ellast = 0 if l1.el_rci==.
label var ellast "After Election"
label var el_rci "incumbent faces periodic multi -party & -candidate elections"
move el_rci el
sort ccode year
* 	and the lags ...
forvalues i = 1(1)7 {
	gen el_rcil`i'=l`i'.el_rci  
}
forvalues i = 1(1)7 {
	replace el_rci = el_rcil`i' if el_rci==.
}
replace el_rci=0 if el_rci==.
*	done!
*	seems like anyone for who we know:
*	held an election in the last 7 years that had q3, 4 5 and 20 positive
*	... is considered to be having a regular opposed election in which inc competes
drop el_rcil* 
gen shorteldem=(l1.el_rci==1 & l2.el_rci==0)
label var shorteldem "=(el_rci==1 & l1.el_rci==0)" 
*	EL_M, EL_W, EL_F
*	Whether (at least one) election was monitored and obs report
gen el_m=(bq45==1) if bq45!=.
label var el_m "at least one round of an election i-observed in yr in cry"
move el_m el
gen el_w=(bq46==1) if bq46!=.
label var el_w "(if i-observed) at least one round of an election West-observed in yr in cry"
move el_w el
gen el_f=(bq47==1) if bq47!=.
label var el_f "(if i-observed) fraud alleged in at least one round of an election W-obs in yr in cry"
move el_f el
replace el_f=. if el_w==0
label def fraudyesno 0 "clean" 1 "FRAUD"
label val el_f fraudyesno
label def obs 0 "Election Not Observed" 1 "Election Observed"
label val el_w obs

*	ODA TOTALS
gen oda_current=oda						
move oda_curr oda
replace oda=oda/cf_1995
gen lnoda=log(oda)
label var oda "tot oda in 1995 const $, Sahr deflator"
label var lnoda "log of tot oda in 1995 const $, Sahr deflator"
gen lnodaoecd=lnoda
tsset ccode year
sort ccode year
*	need to replace with missing anything after 2004 and before 1960
foreach i of varlist ODAAUSTRALIA ODAAUSTRIA ODABELGIUM ODACANADA ODACARDB ODADENMARK ODAFINLAND ///
ODAFRANCE ODAGERMANY ODAGREECE ODAIRELAND ODAITALY ODAJAPAN ODALUXEMBOURG ODANETHERLANDS ODANEW_ZEALAND /// 
ODANORWAY ODAPORTUGAL ODASPAIN ODASWEDEN ODASWITZERLAND ODAUNITED_KINGDOM ODAUNITED_STATES ODAAFRICAN_DEV__FUND /// 
ODAAF__D_B ODAAS__D_B ODAAS__D_B_SPECIAL_FUNDS ODAArab_Agencies ODACOUNCIL_OF_EUROPE ODAEBRD ODAEC ODAEIB ODAGEF /// 
ODAIBRD ODAIDA ODAIDB ODAIDB_SPECIAL_OPER__FUND ODAIFAD ODAIFC ODAIMF  ODAIMF_TRUST_FUND ODAMontreal_Protocol /// 
ODANORDIC_DEVELOPMENT_FUND ODAOTHER_UN ODASAF_and_ESAF  ODAUNDP ODAUNFPA ODAUNHCR ODAUNICEF ODAUNRWA ODAUNTA ///
ODAUN_AGENCIES ODAWFP																							{
	replace `i'=. if year<1960 & year>2004
}
*	Generating 1995 const dollar figures for aid quantities of interest
*	remember that euro is sum of bilateral aid in euro member states; EC is the Community's multilateral aid"
gen odaus=ODAUNITED_STATES
egen odaeumem= rsum(ODAAUSTRIA ODABELGIUM ODADENMARK ODAFINLAND ODAFRANCE ODAGERMANY ODAGREECE ODAIRELAND ODAITALY /// 
	ODALUXEMBOURG ODANETHERLANDS ODANORWAY ODAPORTUGAL ODASPAIN ODASWEDEN ODASWITZERLAND ODAUNITED_KINGDOM)
gen odaec = ODAEC
gen odauk = ODAUNITED_KINGDOM
gen odafr = ODAFRANCE
gen odaswe=ODASWEDEN
gen odaeuro=odaeumem
foreach i in us euro ec uk fr swe	{
	gen odadep`i'oda=oda`i'/oda_curr
	replace oda`i'=oda`i'/cf_1995
	gen odadep`i'=oda`i'/gdpM
	gen lnoda`i'=log(oda`i'+1)
	label var odadep`i'oda "oda `i' over all oda, curr doll"
	label var odadep`i' "oda `i' over gdpM, 1995 const $ both"
	label var oda`i' "tot `i' oda in 1995 const $, Sahr deflator"
	label var lnoda`i' "log of tot `i' oda in 1995 const $, Sahr deflator"
}
*	ODADEP
*	measures of dep on aid, gdppc, growth
gen odadep=(oda*1000000)/gdpM
label var odadep "Aid Dependence, =(oda*1000000)/gdpM"
*	GDP AND POP																									
*	wbpop is not labelled...
label var wbpop "population, in total persons, from World Bank"
gen lngdpM=log(gdpM)
label var lngdpM "log of gdpM, in const 1995 dollars"
gen lnwbpop=log(wbpop)
label var lnwbpop "log of World Bank population"
*	COUPS																																					
*	postCW measures POSTCW (1991) and 1990 and 1989
capture drop postcw
capture label drop cw
gen postcw=0 if year>=1945 & year<=1990
replace postcw=1 if year>=1991 & year<=2004
label def cw 0 "1945-1990" 1 "1991-2004" 
label val postcw cw
*	N OF COUPS
*	correcting - fail==1 for 2004 even if no one failed, need to correct
*	when below condition is satisfied, means exitcode=-888 still in office except Switzerland where 0 because they change every year
replace fail=0 if year==2004 & wordcount(exitcode)==1
*	this part generates variables from the data we have
*	var HCOUPS is n of coups in year, starting with 0
gen hcoups=0 if exitcode!=""
label var hcoups "n exitcode>=3 and <=8 or =16, coups per Archigos 2"
* 	Looping over exitcode to get the correct n of coups
local N=_N
forvalues j=1(1)`N' 																																																{
	local k=wordcount(exitcode[`j'])
	forvalues i=1/`k'																																																{
			if `k'==1																																																	{

				*				someone in previous year had that exitcode and failed in current year

				if ( ( ( real( word(exitcode[`j'-1], -1) )>=3 & real( word(exitcode[`j'-1], -1) )<=8 ) | real( word(exitcode[`j'-1], -1) )==16 ) & fail[`j']==1 & real( substr(ein_outdate[`j'],-14,4))==year[`j']) 	{

						replace hcoups=hcoups+1 in `j'
				}

				if ( ( ( real( word(exitcode[`j'], 1) )>=3 & real( word(exitcode[`j'], 1) )<=8 ) | real( word(exitcode[`j'], 1) )==16 ) & fail[`j']==1 & real( substr(ein_outdate[`j'],-4,4))==year[`j']) 				{

						replace hcoups=hcoups+1 in `j'
				}

			}

			else 																																																		{

				if ( ( ( real( word(exitcode[`j'], `i') )>=3 & real( word(exitcode[`j'], `i') )<=8 ) | real( word(exitcode[`j'], `i') )==16 ) & fail[`j']==1 ) 															{

						replace hcoups=hcoups+1 in `j'
			
				}								
			}
		}		
	}
* Simple dummy HCOUP (=at least one coup in year)
gen hcoup=(hcoups>0) if hcoups!=.
label var hcoup "at least one coup in year, based on HCOUPS (derived from EXITCODE in Archigos)"
* 	if needed, generate n of autogolpes
* 	gen hcoupsauto=(hcoup==1 | autogolpe==1) if exitcode!=""
* 	var ONES is for pie charts of coups: coup-year is 1 if HCOUP, missing otherwise
capture drop ones
gen ones=1 if hcoup==1
label var ones "1 for coup-years (HCOUP=1), missing otherwise"
* 	var SUMHCOUPS this is for an overtime graph
egen sumhcoups=sum(hcoups), by(year)
label var sumhcoups "number of coups"
*	It is also of interest to know what kind of leader country had at end of year - one who came to power through a coup d'etat or no?
*	This will be based ona new var HOWENTER = how previous leader exited
capture drop howenter
gen howenter=. if exitcode!=""
local N=_N
forvalues j=1(1)`N' {
	local k=wordcount(exitcode[`j'])
			if `k'==1 {
				if ( fail[`j'-1]==1 & real( substr(ein_outdate[`j'],-14,4))==year[`j']-1) {
					local j1=`j'-1
					replace howenter=real( word(exitcode[`j'-1], -1) ) in `j1'
			}
		}
			if `k'==1 {
				if ( fail[`j']==1 & real( substr(ein_outdate[`j'],-4,4))==year[`j'] & real( substr(ein_outdate[`j'],-14,4))==year[`j']) {
					replace howenter=real( word(exitcode[`j'], -1) ) in `j'
			}
		}
		else 																																		{
			if ( fail[`j']==1 & (real( substr(ein_outdate[`j'],-4,4) )!=year[`j']  | year[`j']==2004)) 	{
					replace howenter=real( word(exitcode[`j'], -2) ) in `j'
			}
			if ( fail[`j']==1 & real( substr(ein_outdate[`j'],-4,4) )==year[`j'] & year[`j']!=2004)  	{
					replace howenter=real( word(exitcode[`j'], -1) ) in `j'
			}
		}		
}
* 	... filling in the rest of HOWENTER
replace howenter=l1.howenter if howenter==. & l1.howenter!=. & fail!=.
label var howenter "how leader in office at end of year entered (=prev exitcode)"
*	COUPENTRY
*	Now we can create a variable for country with coup-installed leader by exploiting howenter
gen coupentry=( (howenter>=3 & howenter<=8) | howenter==16) if howenter!=.
label var coupentry "country has coup-installed leader at end of year"
*	MILCOUP
*	Now we can create a variable for country with military-installed leaders by exploiting howenter
*	Note because of how Archigos works in some cases (Portugal 1974) where the military starts to hand over power in a regular
*	manner to other military actors this variable will be 0 in some cases even as it likely should be 1
gen milcoup=( (howenter>=5 & howenter<=6) | howenter==16) if howenter!=.
label var coupentry "country has at end of year leader who took power in a mil coup"
*	SUMCOUPENTRY
*	This will be helpful for an overtime graph
capture drop sumcoupentry
egen sumcoupentry=sum(coupentry), by(year)
label var sumcoupentry "countries with coup-installed leaders"
* 	COUPHIST
*	number of recent coups 
* 	a weighted average tracking coup-propensity (last 10 yrs, all 1s yields 1, and a 1 closer to last year means more)
tssmooth ma couphist=hcoups, weights(1/10 <0>)
label var couphist "10-yr history of coups, ma couphist=hcoups, weights(1/10 <0>)"
*	This was coup-derived info only from Archigoes EXITCODE
*	We can now perform a comparison of different datasets on COUP D'ETAT
move hcoups exitcode
move hcoup hcoups
replace m2scoup=0 if hcoup!=. & m2scoup==.
replace m2ucoup=0 if hcoup!=. & m2ucoup==.
label def ssafr 0 "not in Sub-Sah Afr" 1 "Sub-Sah Afr (McGowan coup data)"
label val ssafr ssafr
foreach i in a b m m2 {
	gen `i'scoups=`i'scoup
	replace `i'scoup=1 if `i'scoup>0 & `i'scoup!=.
	move `i'scoup `i'scoup
}
*	Next we need to know about ELECTIONS so that we can code days to competitive election after coup
*	ELC
*	Competitive election in year, includes whether office of leader contested in year
*	* - we could also base it on bq3...bq20 instead of counting unclear as `yes'
capture drop elc
gen elc=(el==1 & bqu3==1 & bqu4==1 & bqu5==1 & bqu20==1) if el!=.
label var elc "competitive election, elc=(el==1 & bq3==1 & bq4==1 & bq5==1 & bq20==1) if el!=."
*	Determine whether elections, or coup came last in year
*	CDATE
*	Code last date on which coup occurred in year
capture drop cdate
gen cdate=. if exitcode!=""
	local N=_N
		forvalues j=1(1)`N' 																																			{
			local k=wordcount(exitcode[`j'])
				forvalues i=1/`k'																																			{
					if ( (  ( real( word(exitcode[`j'], `i') )>=3 & real( word(exitcode[`j'], `i') ) <=8 ) | real( word(exitcode[`j'], `i') )==16 ) ) & hcoup[`j']==1 	{
						replace cdate=date( substr( word(ein_outdate[`j'], `i'), -9, 9 ), "DMY") in `j' 
				}		
		}		
	}
*	EDATE
*	Code last date on which election occurred in year, var 
	capture drop edate
	gen edate=. if cdate!=.
	local N=_N
		forvalues j=1(1)`N' 																																		{
			local k=wordcount(electionid[`j'])
			forvalues i=1/`k'																																		{
					if electionid[`j']!=""	& elc[`j']==1																											{
						replace edate=date( word(mdy[`j'], `i'), "DMY") in `j'
					}		
			}		
	}
* 	DAYS2ELE
*	Days to Election after coup, only for same year events
*	we not condition on ELC (competitive election) here
* 	but all actual codings of days2ele below have a competitive election end the coup spell
capture drop days2ele
gen days2ele=edate-cdate
replace days2ele=. if days2ele<0
label var days2ele "days to election after coup"
* 	CEFAIL
*	country's spell between falling into a coup and then moving to elections 
capture drop cefail
gen cefail=1 if days2ele>0 & days2ele!=.
label var cefail "country in coup spell moves to elections in year"
*	CDATE 
*	Identifier for coup spells: a coup spell can end with elections or with another coup
replace cdate=cdate[_n-1] if cdate==. & cdate[_n-1]!=. & elc!=1 & cefail!=1 & cefail[_n-1]==. & ccode[_n-1]==ccode
*	Use the spell identifier to code rest of CEFAIL 
replace cefail=1 if cefail[_n-1]!=1 & cdate==. & cdate[_n-1]!=. & elc==1 & ccode[_n-1]==ccode
*	this marker - var CECYEAR - will be handy, esp for coups that are ended by elections but then there is a new coup in same year, Bolivia
capture drop cecyear
gen cecyear=(cefail==. & cdate[_n-1]!=. & cdate!=. & cdate[_n-1]!=cdate & elc==1 & cdate[_n-1]<edate & cdate!=. & edate!=.) if (cdate!=. & exitcode!="") 
label var cecyear "coup-ele-coup in year"
*	I can now finish up CEFAIL
replace cefail=1 if cefail==. & cdate[_n-1]!=. & cdate!=. & cdate[_n-1]!=cdate & elc==1 & cdate[_n-1]<edate & cdate!=. & edate!=. 
replace cefail=0 if cefail==. & cdate!=. 
*	Currently last year of a coup has no coup id:
replace cdate=cdate[_n-1] if cdate==. & cdate[_n-1]!=. &  cefail==1  & ccode==ccode[_n-1]
* 	CDATEID and CDATEIDNUM
*	are id's for coup-spells (can end w elections or another coup)
*	based on date of coup and country COW code
capture drop cdatestr
gen cdatestr=string(cdate,"%td")
capture drop cdateid
egen cdateid=group(ccode cdatestr) if cdate!=., label
capture drop cdateidnum
egen cdateidnum=group(ccode cdatestr) if cdate!=.
drop cdatestr
*	Helpful to have CDATE and EDATE non-missing for entire coup-spell
format cdate %td
egen cdate_max=max(cdate), by(cdateid)
drop cdate
rename cdate_max cdate
label var cdate "last date coup took place in year"
format cdate %td
format edate %td
egen edate_max=max(edate) if cdateid!=., by(cdateid)
drop edate
rename edate_max edate
label var edate "date of last election in year"
format edate %td
*	COUPELEDEM
*	whether coup displaced an electoral democracy
gen coupeledem=1 if l1.el_rci==1 & hcoup==1
replace coupeledem=0 if l1.el_rci==0 & hcoup==1
egen coupeledem_max=max(coupeledem) if cdateid!=., by(cdateid)
drop coupeledem
rename coupeledem_max coupeledem
label var coupeledem "coup against electoral democracy"
*	COUPELEDEMTEN
*	whether coup displaced an electoral democracy with some years history
gen coupeledemten=1 if (l1.el_rci==1 & l2.el_rci==1 & l3.el_rci==1 & l4.el_rci==1 & l5.el_rci==1 & l6.el_rci==1 & l7.el_rci==1) & hcoup==1
replace coupeledemten=0 if coupeledemten!=1 & hcoup==1
egen coupeledemten_max=max(coupeledemten) if cdateid!=., by(cdateid)
drop coupeledemten
rename coupeledemten_max coupeledemten
label var coupeledemten "Pre-Coup 15-yrs Dem "
gen coupeledemshort=1 if shorteldem==1 & hcoup==1
replace coupeledemshort=0 if coupeledemshort!=1 & hcoup==1
egen coupeledemshort_max=max(coupeledemshort) if cdateid!=., by(cdateid)
drop coupeledemshort
rename coupeledemshort_max coupeledemshort
label var coupeledemshort "Pre-Coup 1 yr dem"
*	all coups that end with new coups get DAYS2ELE as missing value
replace days2ele=edate-cdate if days2ele==.
replace days2ele=edate-cdate[_n-1] if (days2ele==. | days2ele<0) & cecyear==1
replace days2ele=. if days2ele<0
capture drop days2elet
egen days2elet=max(days2ele), by(cdateid)
replace days2ele=days2elet if days2ele==.
drop days2elet
* 	CE_T
*	length of spell for cefail, time to elections after coup
gen ce_t=0 if cdateid!=.
replace ce_t=ce_t[_n-1]+1 if ce_t[_n-1]!=. & ce_t!=. & cdateid[_n-1]==cdateid[_n]
label var ce_t "cefail spell: time, 0 to n years, cefail is on"
* 	splines CE_T31...
mkspline ce_t3 = ce_t, cubic 
* 	CE_FIRST CF_LAST
*	first and last year of coup spell for cefail,
gen ce_first=(ce_t==0) if cefail!=.
label var ce_first "first year coup spell cefail spell ce_first=(ce_t==0) if cefail!=."
egen ce_tmax=max(ce_t), by(cdateid)
gen ce_last=(ce_tmax==ce_t) if cefail!=.
label var ce_last "last year coup spell ce_last=(ce_tmax==ce_t) if cefail!=."


*	COUP SPELLS WITH OTHER DATA

	capture drop ccyr
	egen ccyr=group(ccode year), label


*	COUP SPELLS WITH POWELL AND THYNE DATA

	capture drop pt_cdate pt_cefail pt_ce_t

*	PT_CDATE 

*	Identifier for coup spells: a coup spell can end with elections or with another coup

	gen pt_cdate=ccyr if ptcoup==1

	gen pt_cefail=1 if pt_cdate!=. & elc==1

	replace pt_cdate=pt_cdate[_n-1] if pt_cdate==. & pt_cdate[_n-1]!=. & elc!=1 & pt_cefail!=1 & pt_cefail[_n-1]!=1 & ptcoup!=1 & ccode==ccode[_n-1]

	replace pt_cefail=1 if pt_cdate[_n-1]!=. & elc==1 & ccode==ccode[_n-1]

	replace pt_cdate=pt_cdate[_n-1] if pt_cdate==. & pt_cdate[_n-1]!=. & pt_cefail==1 & ptcoup!=1 & ccode==ccode[_n-1]


*	I can now finish up PT_CEFAIL

	replace pt_cefail=0 if pt_cefail==. & pt_cdate!=. 


*	Currently last year of a coup has no coup id:

*	replace cdate=cdate[_n-1] if cdate==. & cdate[_n-1]!=. &  cefail==1  & ccode==ccode[_n-1]


* 	PT_CE_T
*	length of spell for cefail, time to elections after coup

	gen pt_ce_t=0 if pt_cdate!=.
	replace pt_ce_t=pt_ce_t[_n-1]+1 if pt_ce_t[_n-1]!=. & pt_ce_t!=. & pt_cdate[_n-1]==pt_cdate[_n]
	label var pt_ce_t "pt cefail spell: time, 0 to n years, cefail is on"


*	COUP SPELLS WITH ALESINA DATA

	capture drop as_cdate as_cefail as_ce_t

*	AS_CDATE 

*	Identifier for coup spells: a coup spell can end with elections or with another coup

	gen as_cdate=ccyr if ascoup==1

	gen as_cefail=1 if as_cdate!=. & elc==1

	replace as_cdate=as_cdate[_n-1] if as_cdate==. & as_cdate[_n-1]!=. & elc!=1 & as_cefail!=1 & as_cefail[_n-1]!=1 & ascoup!=1 & ccode==ccode[_n-1]

	replace as_cefail=1 if as_cdate[_n-1]!=. & elc==1 & ccode==ccode[_n-1]

	replace as_cdate=as_cdate[_n-1] if as_cdate==. & as_cdate[_n-1]!=. & as_cefail==1 & ascoup!=1 & ccode==ccode[_n-1]


*	I can now finish up AS_CEFAIL

	replace as_cefail=0 if as_cefail==. & as_cdate!=. 


*	Currently last year of a coup has no coup id:

*	replace cdate=cdate[_n-1] if cdate==. & cdate[_n-1]!=. &  cefail==1  & ccode==ccode[_n-1]


* 	AS_CE_T
*	length of spell for cefail, time to elections after coup

	gen as_ce_t=0 if as_cdate!=.
	replace as_ce_t=as_ce_t[_n-1]+1 if as_ce_t[_n-1]!=. & as_ce_t!=. & as_cdate[_n-1]==as_cdate[_n]
	label var as_ce_t "Alesina cefail spell: time, 0 to n years, cefail is on"


*	COUP SPELLS WITH BELKIN AND SHOFER DATA

	capture drop bs_cdate bs_cefail bs_ce_t

*	BS_CDATE 

*	Identifier for coup spells: a coup spell can end with elections or with another coup

	gen bs_cdate=ccyr if bscoup==1

	gen bs_cefail=1 if bs_cdate!=. & elc==1

	replace bs_cdate=bs_cdate[_n-1] if bs_cdate==. & bs_cdate[_n-1]!=. & elc!=1 & bs_cefail!=1 & bs_cefail[_n-1]!=1 & bscoup!=1 & ccode==ccode[_n-1]

	replace bs_cefail=1 if bs_cdate[_n-1]!=. & elc==1 & ccode==ccode[_n-1]

	replace bs_cdate=bs_cdate[_n-1] if bs_cdate==. & bs_cdate[_n-1]!=. & bs_cefail==1 & bscoup!=1 & ccode==ccode[_n-1]


*	I can now finish up BS_CEFAIL

	replace bs_cefail=0 if bs_cefail==. & bs_cdate!=. 


*	Currently last year of a coup has no coup id:

*	replace cdate=cdate[_n-1] if cdate==. & cdate[_n-1]!=. &  cefail==1  & ccode==ccode[_n-1]


* 	BS_CE_T
*	length of spell for cefail, time to elections after coup

	gen bs_ce_t=0 if bs_cdate!=.
	replace bs_ce_t=bs_ce_t[_n-1]+1 if bs_ce_t[_n-1]!=. & bs_ce_t!=. & bs_cdate[_n-1]==bs_cdate[_n]
	label var bs_ce_t "BELKIN SHOFER cefail spell: time, 0 to n years, cefail is on"


*	COUP SPELLS WITH MARSHALL AND MARSHALL DATA

	capture drop m2s_cdate m2s_cefail m2s_ce_t

*	M2S_CDATE 

*	Identifier for coup spells: a coup spell can end with elections or with another coup

	gen m2s_cdate=ccyr if m2scoup==1

	gen m2s_cefail=1 if m2s_cdate!=. & elc==1

	replace m2s_cdate=m2s_cdate[_n-1] if m2s_cdate==. & m2s_cdate[_n-1]!=. & elc!=1 & m2s_cefail!=1 & m2s_cefail[_n-1]!=1 & m2scoup!=1 & ccode==ccode[_n-1]

	replace m2s_cefail=1 if m2s_cdate[_n-1]!=. & elc==1 & ccode==ccode[_n-1]

	replace m2s_cdate=m2s_cdate[_n-1] if m2s_cdate==. & m2s_cdate[_n-1]!=. & m2s_cefail==1 & m2scoup!=1 & ccode==ccode[_n-1]


*	I can now finish up M2S_CEFAIL

	replace m2s_cefail=0 if m2s_cefail==. & m2s_cdate!=. 


*	Currently last year of a coup has no coup id:

*	replace cdate=cdate[_n-1] if cdate==. & cdate[_n-1]!=. &  cefail==1  & ccode==ccode[_n-1]


* 	M2S_CE_T
*	length of spell for cefail, time to elections after coup

	gen m2s_ce_t=0 if m2s_cdate!=.
	replace m2s_ce_t=m2s_ce_t[_n-1]+1 if m2s_ce_t[_n-1]!=. & m2s_ce_t!=. & m2s_cdate[_n-1]==m2s_cdate[_n]
	label var m2s_ce_t "Marshall and Marshall cefail spell: time, 0 to n years, cefail is on"


*	browse country year electionid notes leader fail ein_outdate entry exit exitcode hcoups elc days2ele cecyear cdateid cdateidnum cdate edate ce_t pt* as* bs* m2s* if year>=1945 & western==0

*	Powell and Thyne check how coups after 2004 end

	gen ptcoup04t=ptcoup if year>2004

	egen ptcoup04=max(ptcoup04), by(pt_cdate)

	label var ptcoup04 "powell thyne coup starts after 2004"

	capture drop ptcoup04t

	egen ptcoup04ele=max(pt_cefail) if ptcoup04==1, by(pt_cdate)

	label var ptcoup04ele "powell thyne coup ends in election if start after 2004"


* 	EDATEIN5
*	a better measure for competitive election in 5 years, (based on days2ele and so on edate)

	capture drop edatein5
	gen edatein5=0 if hcoups>0 & hcoups!=.
	replace edatein5=1 if (days2ele/365)<=5 & edatein5!=.	
	egen edatein5_n=max(edatein5), by(cdateid)
	drop edatein5
	rename edatein5_n edatein5
	label var edatein5 "competive elections 5 years after coup"
	label def elein5 0 "no elections in that period" 1 "elections held <5 years after coup"
	label val edatein5 elein5


* 	CESPELL and SUMCESPELL
*	countries w cefail non-missing

	capture drop cespell
	gen cespell=1 if cefail!=.

	egen sumcespell=sum(cespell), by(year)


* 	INCOUT
*	incumbent out, leader in pwr at time of election steps down regularly within six mos of election when cefail==1 (missing for cases that are not ended by elections)
* 	notes:
* 	for years in which cefail==1, election took place - leader who was in office is recorded either in that year or next
* 	and we need to check that leader out date in 6 months and that Archog0s has data for year
* 	and that the exitcode for leader is not -888, which would mean outdate is not a date leader out but dataset ending

	capture drop incout
	gen incout=1 if cefail==1 & ( date( substr(  word(ein_outdate, -1) , -9, 9 ), "DMY") - edate)<=180 & ( date( substr(  word(ein_outdate, -1) , -9, 9 ), "DMY") - edate)>0 & word(exitcode,-1)!="-888"
	replace incout=1 if incout==. & cefail==1 & ( date( substr(  word(ein_outdate[_n+1], 1) , -9, 9 ), "DMY") -edate)<=180 & word(exitcode[_n+1],1)!="-888"
	replace incout=0 if incout==. & cefail==1 & exitcode!=""
	egen incout_m=max(incout), by(cdateid)
	drop incout
	rename incout_m incout
	label var incout "when cefail=1, true if ld in office during election out of office in 6 mos"


* 	COUPLEADEROUT
*	coup leader out, leader who committed coup is not in pwr six months following election (within six mos of election when cefail==1)
* 	whenever incout, it must be the case that the leader who committed the coup is out, too
* 	the rest is to check if the entry date of leader in year after election is after coup began (so coup leader lost pwr even before elections)
* 	or whether coup-leader was in office in yr after election and stayed on for 6 mos or more
*	this coding is somewhat noisy - it does not capture Barrientos in Chile who committed a coup, handed over power only to run and win in elections - coded as 1 even though should be 0 [check names maybe]

	capture drop coupleaderout
	gen coupleaderout=1 if incout==1 & cefail==1
	replace coupleaderout=0 if coupleaderout==. & cefail==1 & ( date( substr(  word(ein_outdate[_n+1], 1) , 11, 9 ), "DMY") - edate) > 180 & ( date( substr(  word(ein_outdate[_n+1], 1) , 1, 9 ), "DMY")==cdate) & incout!=.
	replace coupleaderout=1 if coupleaderout==. & cefail==1 &  ( date( substr(  word(ein_outdate[_n+1], 1) , 1, 9 ), "DMY")-cdate)>=1 & incout!=. 
	egen coupleaderout_m=max(coupleaderout), by(cdateid)
	drop coupleaderout
	rename coupleaderout_m coupleaderout
	label var coupleaderout "when cefail=1, true if coup ld in office 6 mos after election"



* 	ELENDSCOUP
*	how many coups followed by election (ever) as opposed by another coup

	gen elendscoup=1 if (edatein5!=. & days2ele!=.) & hcoup==1
	replace elendscoup=0 if (edatein5!=. & days2ele==.) & hcoup==1
	egen elendscoup_n=max(elendscoup), by(cdateid)
	drop elendscoup
	rename elendscoup_n elendscoup
	label var elendscoup "coup ends w ele (or 0 w coup/ongoing) =0/1 (edatein5!=. & days2ele==./!=.) & hcoup==1"


* 	COUPENDED
*	is 1 if either coup or elections end a coup spell

	gen coupended_t=1 if (days2ele!=. | (cecyear==1 & hcoup==1)) & cefail!=. & year==2004
	replace coupended_t=0 if coupended_t==. & cefail!=. & year==2004
	egen coupended=max(coupended_t), by(cdateidnum)
	replace coupended=1 if coupended==. & cefail!=.
	label var coupended "coup has ended (2004 Archigos or 2006 YEP)"
	drop coupended_t

*	HCOUP0 and HCOUP1
*	Did coup take place before or after 1991

	capture drop hcoup0 hcoup1
	gen hcoup0=(hcoup==1 & postcw==0)
	gen hcoup1=(hcoup==1 & postcw==1)
	egen hcoup0_m=max(hcoup0) if cdateid!=., by(cdateid)
	egen hcoup1_m=max(hcoup1) if cdateid!=., by(cdateid)
	replace hcoup0_m=0 if hcoup0_m==. & hcoup1_m==1
	replace hcoup1_m=0 if hcoup1_m==. & hcoup0_m==1
	drop hcoup0 hcoup1
	rename hcoup0_m hcoup0
	rename hcoup1_m hcoup1
	label var hcoup0 "coup took place before 1991, hcoup0=(hcoup==1 & postcw==0)"
	label var hcoup1 "coup took place on or after 1991, hcoup1=(hcoup==1 & postcw==1)"
	
*	note ce_tmax=0 for 1 yr events

	replace ce_tmax=ce_tmax+1

*	mean t to election for coups by year conditional on ending w elections

	egen mean_t2ele=mean(ce_tmax) if hcoup==1 & elendscoup==1, by(year)


*	C_PATH and HCOUP1_PATH will be handy for Polity Graph over t

*	VAR C_PATH
*	Counts years since last coup: does not revert to missing after elections end coup spell

	sort ccode year

	gen c_path=ce_t
	replace c_path=c_path[_n-1]+1 if ccode==ccode[_n-1] & c_path==.
	replace c_path=-1 if ccode==ccode[_n+1] & c_path[_n+1]==0

	label var c_path "years since coup"

*	VAR HCOUP1_PATH
*	whether coup took place after cold war: does not revert to missing after elections end coup spell

	gen hcoup1_path=hcoup1
	replace hcoup1_path=hcoup1_path[_n-1] if ccode==ccode[_n-1] & hcoup1_path==.

	label var hcoup1_path "period in which coup took place"
	label val hcoup1_path cw
	


*	SUMAUTO
*	autogolpes by year
	egen sumauto=sum(autogolpe), by(year)
	egen ymark=tag(year)


*	PREODADEP
*	odadep lagged to year before coup starting spell

	gen preodadep=l1.odadep if hcoup==1
	egen preodadep_max=max(preodadep) if cdateid!=., by(cdateid)
	drop preodadep
	rename preodadep_max preodadep
	label var preodadep "aid dependence, lagged to year before coup that starts spell"


*	COUPDEPCHANGE
*	How does ODA dependence change in year of coup?

	gen coupdepchange=odadep-preodadep if hcoup==1	
	label var coupdepchange "odadep-l1.odadep if hcoup==1"

*	ODAIN5
*	What about ODA dependence for the first five years of the coup spell for ones that end in elections and for those that do not, after 1991?	
	
	sort cdateid
	by cdateid: egen odain5=mean(odadep) if ce_t<=4
	label var odain5 "aid dep mean of country <=5 years into coup"

	sort ccode year

	gen gdppc=gdpM/wbpop
*	wbpoptot is sth I got from WB Dev Ind
	replace gdppc=gdpM/wbpoptot if gdppc==.
	gen lngdppc=log(gdppc)

	capture drop growth
	gen growth=(l1.gdpM-l2.gdpM)/l2.gdpM
	label var growth "growth prev year, =(l1.gdpM-l2.gdpM)/l2.gdpM"

* 	Using newer WB data on gdp, pop to gen lnwbgdppc, wbodadep, growth

	capture drop wbgdppc lnwbgdppc wbodadep

* 	WB gdp is in current $, use Sahr defl to first convert it to const 1995 $

	gen wbgdp_current=wbgdp						
	move wbgdp_curr wbgdp
	replace wbgdp=wbgdp/cf_1995
	label var wbgdp " World Bank GDP (dev ind) in 1995 const $, Sahr deflator"

*	growth

	capture drop wbgrowth
	gen wbgrowth=(l1.wbgdp-l2.wbgdp)/l2.wbgdp
	label var wbgrowth "growth prev year (WB gdp data), =(l1.wbgdp-l2.wbgdp)/l2.wbgdp"

*	...per capita

	gen wbgdppc=wbgdp/wbpoptot
	label var wbgdppc "WB Dev Indicators, =wbgdp/wbpoptot"

*	...log of that

	gen lnwbgdppc=log(wbgdppc)
	label var lnwbgdppc "WB Dev Indicators, =log(wbgdp/wbpoptot)"

*	odadep

	capture drop wbodadep
	gen wbodadep=(oda*1000000)/wbgdp
	label var wbodadep "WB Dev Indicators and OECD aid, =oda*1000000/wbgdp"

********************
*** Merge in CAM ***
********************

merge ccode year using CAM_temp.dta
	drop _merge 
	label var c_success "Successful combat-officer coup"
	label var e_success "Successful elite-officer coup"

*********************************
*** COUP SPELLS WITH CAM DATA ***
*********************************
	
	tsset ccode year	
	gen odadepL1=l1.odadep	
	gen lngdppcL1=l1.lngdppc	
	gen odadepLpcw=l1.odadep*postcw	
	gen lngdppcLpcw=l1.lngdppc*postcw	
	gen growthLpcw=growth*postcw	
	gen colfrapcw=colfra*postcw	
	gen coupeledempcw=coupeledem*postcw	
	gen milcouppcw=milcoup*postcw	
	gen ce_tpcw=ce_t*postcw	
	gen ce_tsq = ce_t*ce_t	
	gen couphistpcw=couphist*postcw	
	gen el_rciLpcw=l1.el_rci*postcw
	
	capture drop camE_cdate camE_cefail camE_ce_t camC_cdate camC_cefail camC_ce_t

	*** Identifier for coup spells, differentiated by elite and combat: a coup spell can end with elections or with another coup

	gen camE_cdate=ccyr if e_success==1
	gen camC_cdate=ccyr if c_success==1

	gen camE_cefail=1 if camE_cdate!=. & elc==1
	gen camC_cefail=1 if camC_cdate!=. & elc==1

	replace camE_cdate=camE_cdate[_n-1] if camE_cdate==. & ///
	camE_cdate[_n-1]!=. & elc!=1 & camE_cefail!=1 & ///
	camE_cefail[_n-1]!=1 & e_success!=1 & ccode==ccode[_n-1]
	
	replace camC_cdate=camC_cdate[_n-1] if camC_cdate==. & ///
	camC_cdate[_n-1]!=. & elc!=1 & camC_cefail!=1 & ///
	camC_cefail[_n-1]!=1 & c_success!=1 & ccode==ccode[_n-1]

	replace camE_cefail=1 if camE_cdate[_n-1]!=. & elc==1 & ccode==ccode[_n-1]
	replace camC_cefail=1 if camC_cdate[_n-1]!=. & elc==1 & ccode==ccode[_n-1]

	replace camE_cdate=camE_cdate[_n-1] if camE_cdate==. & ///
	camE_cdate[_n-1]!=. & camE_cefail==1 & e_success!=1 & ccode==ccode[_n-1]

	replace camC_cdate=camC_cdate[_n-1] if camC_cdate==. & ///
	camC_cdate[_n-1]!=. & camC_cefail==1 & c_success!=1 & ccode==ccode[_n-1]

*	I can now finish up PT_CEFAIL

	replace camE_cefail=0 if camE_cefail==. & camE_cdate!=. 
	replace camC_cefail=0 if camC_cefail==. & camC_cdate!=. 


*	Currently last year of a coup has no coup id:

*	replace cdate=cdate[_n-1] if cdate==. & cdate[_n-1]!=. &  cefail==1  & ccode==ccode[_n-1]


* 	PT_CE_T
*	length of spell for cefail, time to elections after coup

	gen camE_ce_t=0 if camE_cdate!=.
	replace camE_ce_t=camE_ce_t[_n-1]+1 if camE_ce_t[_n-1]!=. & ///
	camE_ce_t!=. & camE_cdate[_n-1]==camE_cdate[_n]
	label var camE_ce_t "CAM elite coup cefail spell: time, 0 to n years, cefail is on"
	
	gen camC_ce_t=0 if camC_cdate!=.
	replace camC_ce_t=camC_ce_t[_n-1]+1 if camC_ce_t[_n-1]!=. & ///
	camC_ce_t!=. & camC_cdate[_n-1]==camC_cdate[_n]
	label var camC_ce_t "CAM combat coup cefail spell: time, 0 to n years, cefail is on"
	
	set more off
	probit camE_cefail odadepL1 lngdppcL1 growth colfra coupeledem camE_ce_t if year<1991, vce(cluster cdateid)	
	est store oa3_m1
	probit camC_cefail odadepL1 lngdppcL1 growth colfra coupeledem camC_ce_t if year<1991, vce(cluster cdateid)
	est store oa3_m2
	probit camE_cefail odadepL1 lngdppcL1 growth colfra coupeledem camE_ce_t if year>1991, vce(cluster cdateid)	
	est store oa3_m3
	probit camC_cefail odadepL1 lngdppcL1 growth colfra coupeledem camC_ce_t if year>1991, vce(cluster cdateid)
	est store oa3_m4
	estsimp probit camC_cefail odadepL1 lngdppcL1 growth colfra coupeledem camC_ce_t if year>1991, vce(cluster cdateid)
	setx odadepL1 (p25) (lngdppcL1 growth camC_ce_t) mean (colfra coupeledem) median
	simqi, prval(1) 
	setx odadepL1 (p75) (lngdppcL1 growth camC_ce_t) mean (colfra coupeledem) median
	simqi, prval(1) 

***Table OA3: 
esttab oa3_m1 oa3_m2 oa3_m3 oa3_m4 ///
using oa3.csv, ///
title("Any coup") ///
replace ///
mtitle("Elite (CW)" "Combat (CW)" ///
"Elite (post CW)" "Combat (post CW)") /// 
compress nogap ///
label ///
scalars("chi2 $\chi^2$" "p Prob $> \chi^2$") ///
sfmt(%8.3f) ///
se(%8.3f) ///
b(%8.3f) ///
star(* 0.10 ** 0.05 *** 0.01) 
