/*
April 23, 2024
Study 2: Mode of Social Contact, Emotional Expression, and Well-being in Late Life
*/

cd "C:\Users\zsyan\Box\SZhang\Lab\06 Dissertation\data_dissertation"
set scheme cleanplots

use ema_s2, clear   // n=6262


* Global mean center
center a3, gen(a3c)
center socialconvoy_n, gen(socialconvoy_nc)
center hlth, gen(hlthc)
global globalcov a3c female minority a6r somecol colmore hlthc socialconvoy_nc  


* Person mean center 
by cid, sort: center morning afternoon evening, prefix(d) mean(m)
global h3cov dafternoon mafternoon devening mevening

global contact person person_n operson operson_n person_t person_only ///
			   phone  phone_n  ophone  ophone_n  phone_t  phone_only  ///
			   person_refphone person_phone_both
by cid, sort: center $contact, prefix(d) mean(m)

global emo posemo negemo posemo_sum negemo_sum anx anger sad
by cid, sort: center $emo, prefix(d) mean(m)


save ema_s2, replace



********************************** DESCRIPTIVES (Table 1) *******************************************
use ema_s2, clear

fre s2sample

global descriptive a3 female minority a6r hsless somecol colmore hlth socialconvoy_n 
tabstat $descriptive if time==1 & s2samplenew==1, stats(mean sd sum min max N) col(stat) long format(%5.2f) 

global h3descriptive pos neg posemo negemo person_t phone_t n_snippet wcfromliwc
tabstat $h3descriptive if ear_updated==1 & s2samplenew==1, stats(mean sd sum min max N) col(stat) long format(%10.2f)   // n=4,891  pos&neg mood has additional missing data


tab tperson tphone if s2samplenew==1 
di 2969/5572    // in person only  .53
di 517 /5572    // phone only      .09
di 1231/5572    // both            .22
di 855 /5572    // neither         .15


** double check proportions
fre person_only phone_only if s2samplenew==1    // in person only = .53, phone only = .09


** proportion of speaking sound files 
use ema_ear
fre spoken if s2samplenew==1



***************************************** SAMPLE COMPARISON  ************************************************

use ema_s2, clear

collapse (mean) s2samplenew edu $descriptive, by(cid)

robvar a3, by(s2samplenew)   // equal
ttest a3, by(s2samplenew)    // t=1.32, p=.19
robvar hlth, by(s2samplenew)   // equal
ttest hlth, by(s2samplenew)   // t=-1.61, p=.11
esize two hlth, by(s2samplenew) cohensd

tab female s2samplenew, row chi2 V   // p=.47
tab minority s2samplenew, row chi2 V   // X-saqured=44.22, p=.003
	cc minority s2samplenew    		   // OR and 95% CI
tab edu s2samplenew, row chi2 V        // X-saqured=9.45, p=.009     see the end of the file for 95% CI (bootstrap)
tab hsless s2samplenew, row chi2 V    
tab somecol s2samplenew, row chi2 V   
tab colmore s2samplenew, row chi2 V   



********************************* BIVARIATES (Supp Table 1) *******************************************

use ema_s2, clear

* Aggregate for bivariates
global h3descriptive2 pos neg posemo negemo person_t phone_t wcfromliwc
collapse (mean) $descriptive $h3descriptive2 edu, by(cid)

** Supp table 1
global pwvar a3 female minority a6r somecol colmore hlth socialconvoy_n pos neg posemo negemo person_t phone_t wcfromliwc
pwcorr $pwvar, star(.05) sig
asdoc pwcorr $pwvar, star(.05) sig save(supp_table1.rtf)


** Supp table 2 (Cramer's V)
// female minority a6r edu
tab female minority, chi2 V
tab female a6r, chi2 V
tab female edu, chi2 V

tab minority a6r, chi2 V
tab minority edu, chi2 V

tab a6r edu, chi2 V

************************************** MAIN ANALYSIS *******************************************

use ema_s2, clear


* M1: mode of contact -> emotional expression 
** Outcome variables: posemo negemo

br cid date datetime

*** Empty models
mixed posemo if s2samplenew==1 || cid: 
	estat icc     // ICC = .16
mixed negemo if s2samplenew==1 || cid: 
	estat icc     // ICC = .09

mixed posemo if s2samplenew==1 || cid: || date:
	estat icc     // ICC(cid) = 0.16, ICC(date) = 0.20

mixed negemo if s2samplenew==1 || cid: || date:
	estat icc     // ICC(cid) = 0.08, ICC(date) = 0.09


** M1 (table 2)

eststo clear
eststo: mixed posemo dperson_t mperson_t dphone_t mphone_t $globalcov $h3cov if s2samplenew==1 ///
			|| cid: dperson_t dphone_t,
eststo: mixed negemo dperson_t mperson_t dphone_t mphone_t $globalcov $h3cov if s2samplenew==1 ///
			|| cid: dperson_t dphone_t,

esttab, b(2) p compress wide varwidth(20) noomitted ///
		order (_cons dperson_t dphone_t mperson_t mphone_t dafternoon devening) ///
		drop  (mafternoon mevening) ///
		transform(lns*: exp(2*@) 2*exp(2*@) )

esttab, b(2) ci compress wide varwidth(20) noomitted ///
		order (_cons dperson_t dphone_t mperson_t mphone_t dafternoon devening) ///
		drop  (mafternoon mevening) ///
		transform(lns*: exp(2*@) 2*exp(2*@) )

esttab, b(2) se compress wide varwidth(20) noomitted ///
		order (_cons dperson_t dphone_t mperson_t mphone_t dafternoon devening) ///
		drop  (mafternoon mevening) ///
		transform(lns*: exp(2*@) 2*exp(2*@) )

// more pos during both in person and phone. more neg only during in-person 



////////////////////////////////////////////////////////////////////////////////////////////////////////////


* M2: Emotional expression -> mood
** outcome: pos neg

*** Empty models
mixed pos if s2samplenew==1 || cid: 
	estat icc     // ICC = .75
mixed neg if s2samplenew==1 || cid: 
	estat icc     // ICC = .54

mixed pos if s2samplenew==1 || cid:  || date: 
	estat icc     // ICC(cid) = 0.73, ICC(date) = 0.81  
mixed neg if s2samplenew==1 || cid:  || date: 
	estat icc     // ICC(cid) = 0.53, ICC(date) = 0.63  




** M2 (Table 3)

eststo clear
eststo: mixed pos dposemo mposemo dnegemo mnegemo $globalcov $h3cov if s2samplenew==1 || cid:  
eststo: mixed neg dposemo mposemo dnegemo mnegemo $globalcov $h3cov if s2samplenew==1 || cid:  

esttab, b(2) p compress wide varwidth(20) noomitted ///
		order (_cons dposemo dnegemo mposemo mnegemo dafternoon devening) ///
		drop  (mafternoon mevening)

esttab, b(2) ci compress wide varwidth(20) noomitted ///
		order (_cons dposemo dnegemo mposemo mnegemo dafternoon devening) ///
		drop  (mafternoon mevening) ///
		transform(lns*: exp(2*@) 2*exp(2*@) )

// posotive emotional expression was associated with positive mood, but not neg mood. 
// Negative expression wasn't associated with either pos or neg mood 



//////////////////////////////////////////////////////////////////////////////////////////////////////////////


* M3: Emotion expression x modality -> mood

** M3a: emotion expression x modality -> mood (interaction models) (Table 4) 

global interemomode c.dposemo#c.dperson_only c.dposemo#c.dphone_only ///
					c.dnegemo#c.dperson_only c.dnegemo#c.dphone_only ///
				 	c.dposemo#c.mperson_only c.dposemo#c.mphone_only ///
				  	c.dnegemo#c.mperson_only c.dnegemo#c.mphone_only 

eststo clear

eststo: mixed pos dposemo mposemo dnegemo mnegemo dperson_only mperson_only dphone_only mphone_only ///
				  $interemomode $globalcov $h3cov if s2samplenew==1 || cid: dperson_only dphone_only,

eststo: mixed neg dposemo mposemo dnegemo mnegemo dperson_only mperson_only dphone_only mphone_only /// 
 				  $interemomode $globalcov $h3cov if s2samplenew==1 || cid: dperson_only dphone_only,

esttab, b(2) p compress wide varwidth(20) noomitted ///
		order (_cons ///
			   dposemo dnegemo mposemo mnegemo ///
			   dperson_only dphone_only mperson_only mphone_only /// 
			   c.dposemo#c.dperson_only c.dposemo#c.dphone_only ///
			   c.dnegemo#c.dperson_only c.dnegemo#c.dphone_only ///
			   c.dposemo#c.mperson_only c.dposemo#c.mphone_only ///
			   c.dnegemo#c.mperson_only c.dnegemo#c.mphone_only ///
			   dafternoon devening) ///
		drop  (mafternoon mevening) ///
		transform(lns*: exp(2*@) 2*exp(2*@) ) 

esttab, b(2) ci compress wide varwidth(20) noomitted ///
		order (_cons ///
			   dposemo dnegemo mposemo mnegemo ///
			   dperson_only dphone_only mperson_only mphone_only /// 
			   c.dposemo#c.dperson_only c.dposemo#c.dphone_only ///
			   c.dnegemo#c.dperson_only c.dnegemo#c.dphone_only ///
			   c.dposemo#c.mperson_only c.dposemo#c.mphone_only ///
			   c.dnegemo#c.mperson_only c.dnegemo#c.mphone_only ///
			   dafternoon devening) ///
		drop  (mafternoon mevening) ///
		transform(lns*: exp(2*@) 2*exp(2*@) ) 


// pos mood model main: positive expression and in-person contact -> higher pos mood 
// pos mood model interaction: c.dposemo#c.mperson_only
// neg mood model main: in-person contact -> lower neg mood. phone contact -> higher neg mood
// neg mood model interaction: none 


* plot interaction: c.dposemo#c.mperson_only

sum dposemo mperson_only
/* 
    Variable |        Obs        Mean    Std. dev.       Min        Max
-------------+---------------------------------------------------------
     dposemo |      4,898   -1.60e-09     2.15669  -6.902465   30.04583
mperson_only |      6,262    .4310125     .306551          0          1
 */

mixed pos dposemo mposemo dnegemo mnegemo dperson_only mperson_only dphone_only mphone_only ///
				  $interemomode $globalcov $h3cov if s2samplenew==1 || cid: dposemo dnegemo,

	margins, at(dposemo=(-2 (1) 2) mperson_only=(0.1 0.7))
	marginsplot, xdim(dposemo)

	marginsplot, xdim(dposemo) ///
			 graphregion(color(white)) recast(line) recastci(rarea) ///
             ytitle ("Positive Mood", size(meds) margin(small)) /// 
             xtitle ("Verbal Communication of Positive Emotion", size(meds) margin(small)) ///
             xlabel (-2 "0" -1 "1" 0 "2" 1 "3" 2 "4") ///
             legend(size(*1.2) order(4 "More In-person Contact" 3 "Less In-person Contact") ///
             cols(1) ring(0) position(11) bmargin(medium)) ///
             ciopts(fcolor(%30) lwidth(none)) ///
             plot1opts(lpattern(dash) lwidth(thick)) plot2opts(lpattern(solid) lwidth(thick)) ///
             title("") 

graph export "C:\Users\zsyan\Box\SZhang\Lab\06 Dissertation\data_dissertation\plot\s2_figure3.jpg", ///
	as(jpg) name("Graph") quality(100) replace

graph export "C:\Users\zsyan\Box\SZhang\Lab\06 Dissertation\data_dissertation\plot\s2_figure3.tif", /// 
	as(tif) name("Graph") replace

graph export "C:\Users\zsyan\Box\SZhang\Lab\06 Dissertation\data_dissertation\plot\s2_figure3.png", ///
	as(png) name("Graph") replace


*** Simple slopes
	margins, at(mperson_only=(0.1 0.7)) dydx(dposemo)

/* 
1._at: mperson_only = .1
2._at: mperson_only = .7
------------------------------------------------------------------------------
             |            Delta-method
             |      dy/dx   std. err.      z    P>|z|     [95% conf. interval]
-------------+----------------------------------------------------------------
dposemo      |
         _at |
          1  |   .0300209   .0074658     4.02   0.000     .0153882    .0446536
          2  |   .0082017   .0040104     2.05   0.041     .0003415    .0160618
------------------------------------------------------------------------------
 */


// Positive expression was associated with better mood among the sample. 
// The effect was stronger among people who had less in-person contact on average across the study period. 







****************************************** SENSITIVITY TESTS *******************************************

use ema_s2, clear

* ST1: Direct comparison between in-person and phone contact 

br cid time social_valid person_refphone person_phone_both tperson tphone dperson_refphone mperson_refphone

** ST1a: social contact -> emotional expression

eststo clear

eststo: mixed posemo dperson_refphone mperson_refphone $globalcov $h3cov ///
			if s2samplenew==1 & social_valid==1 & person_phone_both==0 || cid: dperson_refphone,

eststo: mixed negemo dperson_refphone mperson_refphone $globalcov $h3cov ///
			if s2samplenew==1 & social_valid==1 & person_phone_both==0 || cid: dperson_refphone,

esttab, b(2) p compress wide varwidth(20) noomitted ///
		order (_cons dperson_refphone mperson_refphone dafternoon devening) ///
		transform(lns*: exp(2*@) 2*exp(2*@) )

esttab, b(2) ci compress wide varwidth(20) noomitted ///
		order (_cons dperson_refphone mperson_refphone dafternoon devening) ///
		transform(lns*: exp(2*@) 2*exp(2*@) )


** Effect size

*** original model 

meglm posemo dperson_refphone mperson_refphone $globalcov $h3cov ///
	  if s2samplenew==1 & social_valid==1 & person_phone_both==0  ///
	  || cid: ,

	matrix ab = e(b)
	matrix list ab

	global vab = ab[1,17]    
	di $vab
	constraint 1 _b[/var(_cons[cid])] = ab[1,16]


*** null model 

meglm posemo if s2samplenew==1 & social_valid==1 & person_phone_both==0 ///
	  || cid: , constraint(1)
	
	matrix null = e(b)
	matrix list null

	global vnull = null[1,3]

global r2ab = ($vnull - $vab)/$vnull


*** reduced model

meglm posemo                 mperson_refphone $globalcov $h3cov ///
	  if s2samplenew==1 & social_valid==1 & person_phone_both==0 ///
	  || cid: , constraint(1)

	matrix a = e(b)
	matrix list a

	global va = a[1,16]     

	global r2a = ($vnull - $va) /$vnull
	global f2b = ($r2ab - $r2a)/(1 - $r2ab)
	di "Effect size = $f2b"


** ST1b: emotional expression x mode of contact -> mood (didn't report)

global interemomode_st ///
	   c.dposemo#c.dperson_refphone c.dnegemo#c.dperson_refphone ///
	   c.dposemo#c.mperson_refphone c.dnegemo#c.mperson_refphone

global interemomode c.dposemo#c.dperson_only c.dposemo#c.dphone_only ///
					c.dnegemo#c.dperson_only c.dnegemo#c.dphone_only ///
				 	c.dposemo#c.mperson_only c.dposemo#c.mphone_only ///
				  	c.dnegemo#c.mperson_only c.dnegemo#c.mphone_only 


eststo clear

eststo: mixed pos dperson_refphone mperson_refphone posemo negemo ///
			$interemomode_st $globalcov $h3cov ///
			if s2samplenew==1 & social_valid==1 & person_phone_both==0 || cid: dperson_refphone,

eststo: mixed neg dperson_refphone mperson_refphone posemo negemo ///
			$interemomode_st $globalcov $h3cov ///
			if s2samplenew==1 & social_valid==1 & person_phone_both==0 || cid: dperson_refphone,

esttab, b(2) p compress wide varwidth(20) noomitted ///
		order (_cons dperson_refphone mperson_refphone posemo negemo ///
			  c.dposemo#c.dperson_refphone c.dnegemo#c.dperson_refphone ///
			  c.dposemo#c.mperson_refphone c.dnegemo#c.mperson_refphone ///
			  dafternoon devening) ///
		transform(lns*: exp(2*@) 2*exp(2*@) )





* ST2: Rerun M1 (mode of contact -> emotion expression), taking take of social ties into consideration 

** ST2a: Differentiate spouse and others- rerun the models with 3h assessments without spouses

eststo clear

eststo: mixed posemo dperson_t mperson_t dphone_t mphone_t $globalcov $h3cov if spouse==0 || cid: ,
eststo: mixed negemo dperson_t mperson_t dphone_t mphone_t $globalcov $h3cov if spouse==0 || cid: ,
eststo: mixed anx    dperson_t mperson_t dphone_t mphone_t $globalcov $h3cov if spouse==0 || cid: ,
eststo: mixed anger  dperson_t mperson_t dphone_t mphone_t $globalcov $h3cov if spouse==0 || cid: ,
eststo: mixed sad    dperson_t mperson_t dphone_t mphone_t $globalcov $h3cov if spouse==0 || cid: ,

esttab, b(2) se compress wide varwidth(20) noomitted ///
		order (_cons dperson_t dphone_t dafternoon devening ///
			   		 mperson_t mphone_t mafternoon mevening) ///
		transform(lns*: exp(2*@) 2*exp(2*@) )

// results hold: 
// more pos during both in person and phone, 
// more neg (anxious, anger, and sadness) only during in-person 





**************************************** PREP: DATA VISUALIZATION IN R *******************************************

use ema_s2, clear

keep if s2samplenew==1
drop if posemo > 30 & posemo != .

collapse (mean) pos neg posemo negemo, by(time)
keep if posemo!=.
ren pos posmood
ren neg negmood

save s2_visualization1
export excel s2_visualization1.xlsx, firstrow(variables) nolabel replace


use ema_s2, clear
keep if s2samplenew==1
br cid time posemo if posemo > 30 & posemo != .         // one dropped for visualization purpose
drop if posemo > 30 & posemo != .
export excel s2_visualization2.xlsx, firstrow(variables) nolabel replace





***************************************** Chi Square 95% CI (Bootstrap) ******************************************
tab edu s2samplenew, row chi2 V  

* Bootstrap program 
capture program drop cramerV
program define cramerV, rclass
    version 15
    
    syntax anything(name=vars) [if] [in]
    marksample touse, novarlist
	    tokenize `vars'
    	local rvar `1'
    	local cvar `2'

	    confirm variable `rvar'
    	confirm variable `cvar'

    quietly tabulate `rvar' `cvar' if `touse', chi2 matcell(M)

    if (missing(r(N))) {
        return scalar V   = .
        return scalar phi = .
        return scalar N   = 0
        return scalar k   = .
        exit
    }

    ** Compute Cramér's V and phi
    scalar N  = r(N)
    scalar X2 = r(chi2)
    scalar rr = rowsof(M)
    scalar cc = colsof(M)
    scalar k  = min(rr-1, cc-1)
    if (k<=0 | N<=0) {
        return scalar V   = .
        return scalar phi = .
        return scalar N   = N
        return scalar k   = k
        exit
    }

    scalar V   = sqrt(X2/(N*k))   
    scalar phi = sqrt(X2/N)       

    ** Return values 
    return scalar V   = V
    return scalar phi = phi
    return scalar N   = N
    return scalar k   = k
end


* Perform bootstrap
set seed 12345
bootstrap V=r(V) phi=r(phi), reps(2000) seed(12345): ///
    cramerV edu s2samplenew if !missing(edu, s2samplenew)

