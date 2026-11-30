********************************
* Cleaning 
********************************

version 16
clear all
set more off

***************************************************************************** 
******************************** Women baseline *****************************
***************************************************************************** 
clear all 

//use "$draw/women_baseline_working_20251008.dta", clear 
use "M:\개인자료\analysis_UNC\data\safi-fp_baseline_women_public.dta", clear 


								 *******************************************************  
								 ********** check codebook for all var ****************** 
								 *******************************************************  

// Sheet 1: Variable names and question labels
/*preserve
    describe, replace clear

    export excel name varlab type vallab using "M:\개인자료\analysis_UNC\codebook.xlsx", ///
        sheet("Variables") firstrow(variables) replace
restore

// Sheet 2: Numeric codes and their response labels
preserve
    uselabel, clear

    export excel lname value label using "M:\개인자료\analysis_UNC\codebook.xlsx", ///
        sheet("Response_codes", replace) firstrow(variables)
restore */


								 *******************************************************  
								 ********** Covariate : other controls****************** 
								 *******************************************************  
 		 
** other controls 
		//sub-county id 
		//destring subcounty_id_pl, gen (subcounty_id)
		
		//1. age 
		clonevar age =  s1_3respage  
		egen age_cat = cut(age), at(15, 20, 25, 30, 35, 99)
		label define age_cat_label 15 "15-19" 20 "20-24" 25 "25-29" 30 "30-34" 35 "35 and above"
		label values age_cat age_cat_label
		label variable age_cat "Age Category"
			
		//2. household wealth - Following Kenya dhs 2022 wealth index construction 
				
		local asset_vars ///
		s2_1elect s2_2agri s2_3help s2_4a_bicycle s2_4b_motorcycle s2_4c_cart ///
		s2_4d_motorvehicle s2_4e_motorboat s2_4f_clock s2_4g_radio s2_4h_tv ///
		s2_4i_mobphone s2_4j_tablet s2_4k_fridge s2_4l_kerostove s2_4m_charcoalstove ///
		s2_4n_electricstove s2_4o_electricfan s2_4p_mosquitonet s2_4q_mattress ///
		s2_4r_bed s2_4s_blanket s2_4t_tablet s2_4u_keroslamp s2_4v_torch ///
		s2_4w_sewmachine s2_4x_sofa s2_4y_computer s2_4z_electriciron ///
		s2_4aa_charcoaliron s2_4bb_musicsystem s2_4cc_dvdplayer
		
		summarize `asset_vars'
		
		* pca 
		global asset_vars ///
		s2_1elect s2_2agri s2_3help s2_4a_bicycle s2_4b_motorcycle s2_4c_cart ///
		s2_4d_motorvehicle s2_4e_motorboat s2_4f_clock s2_4g_radio s2_4h_tv ///
		s2_4i_mobphone s2_4j_tablet s2_4k_fridge s2_4l_kerostove s2_4m_charcoalstove ///
		s2_4n_electricstove s2_4o_electricfan s2_4p_mosquitonet s2_4q_mattress ///
		s2_4r_bed s2_4s_blanket s2_4t_tablet s2_4u_keroslamp s2_4v_torch ///
		s2_4w_sewmachine s2_4x_sofa s2_4y_computer s2_4z_electriciron ///
		s2_4aa_charcoaliron s2_4bb_musicsystem s2_4cc_dvdplayer
		
		pca $asset_vars , components(1)
		predict wealth_score, score
		label var wealth_score "Common wealth score"
 
		// --- 5. Create wealth quintiles ---
		// This step divides households into five equal groups, from poorest to richest.
		xtile wealth_quintile = wealth_score, nq(5)

		// Label the quintiles for clarity
		label var wealth_quintile "Wealth Quintile"
		label define quintile_lbl 1 "Poorest" 2 "Poorer" 3 "Middle" 4 "Richer" 5 "Richest", replace
		label values wealth_quintile quintile_lbl

		
		//distance to facilities q5_14 and q5_15 
		gen byte distance_close = .
		replace distance_close = 1 if s5_14facwork == 1 | s5_15fachome == 1
		replace distance_close = 0 if s5_15fachome == 0 & inlist(s5_14facwork, 0, 88)
		label define distance_close_lbl 0 "No" 1 "Yes", replace
		label values distance_close distance_close_lbl
		
		//N of living children 
		clonevar LivingChildren_re = LivingChildren
		replace LivingChildren_re = 0 if EverGivenBirth == 0 //zero includes gave birth but dead, also never gave birth 
		
 	 *******************************************************  
								 ********** Covariate : empowerment of women *********** 
								 *******************************************************  

								 ****** women's instruments are available for economic empowerment ******* 

//2. education years 
	gen tot_edu_years = . 
	replace tot_edu_years = 0 if s3_1attschool == 2
	replace tot_edu_years = 1 if s3_1attschool == 1 &  s3_2highestlvl == 1 & s3_3primary == 1
	replace tot_edu_years = 2 if s3_1attschool == 1 &  s3_2highestlvl == 1 &  s3_3primary == 2
	replace tot_edu_years = 3 if s3_1attschool == 1 &  s3_2highestlvl == 1 &  s3_3primary == 3
	replace tot_edu_years = 4 if s3_1attschool == 1 &  s3_2highestlvl == 1 &  s3_3primary == 4
	replace tot_edu_years = 5 if s3_1attschool == 1 &  s3_2highestlvl == 1 &  s3_3primary == 5
	replace tot_edu_years = 6 if s3_1attschool == 1 &  s3_2highestlvl == 1 &  s3_3primary == 6
	replace tot_edu_years = 7 if s3_1attschool == 1 &  s3_2highestlvl == 1 &  s3_3primary == 7
	replace tot_edu_years = 8 if s3_1attschool == 1 &  s3_2highestlvl == 1 &  s3_3primary == 8
	replace tot_edu_years = 9 if s3_1attschool == 1 &  s3_2highestlvl == 3 &  s3_4secondary == 1
	replace tot_edu_years = 10 if s3_1attschool == 1 &  s3_2highestlvl == 3 &  s3_4secondary == 2
	replace tot_edu_years = 11 if s3_1attschool == 1 &  s3_2highestlvl == 3 &  s3_4secondary == 3
	replace tot_edu_years = 12 if s3_1attschool == 1 &  s3_2highestlvl == 3 &  s3_4secondary == 4
	replace tot_edu_years = 13 if s3_1attschool == 1 &  s3_2highestlvl == 3 &  s3_4secondary == 5
	replace tot_edu_years = 14 if s3_1attschool == 1 &  s3_2highestlvl == 3 &  s3_4secondary == 6
	replace tot_edu_years = 15 if s3_1attschool == 1 &  s3_2highestlvl > 3  & s3_2highestlvl<.
	replace tot_edu_years = 12 if s3_1attschool == 1 &  s3_2highestlvl ==2  & s3_2highestlvl<. // mutated 19 post-graduates for secondary school as 12 years, as a mean value 

	label define tot_edu_years 15 "15+ years"
	label values tot_edu_years tot_edu_years
	label variable tot_edu_years "tot years of edu (turncated after secondary)"

//2-1. cat variable for education level 
	clonevar cat_edu_level = s3_2highestlvl //highest level of education 
	gen b_secondary = inlist(cat_edu_level, 3,4,5,77)
	replace b_secondary =. if cat_edu_level==.
	label define secondary_lbl  1 "Attended secondary or higher" 0 "primary or postprimary+vocational training"
	label values b_secondary secondary_lbl 
	label variable b_secondary "had secondary education"
	
//3. employment - currently employed other than househowork or had ever employed in the past 12 months and PAID
//  Worked in the last 12 months, regardless of payment
	gen byte b_employment = .
	replace b_employment = 1 if s3_7work7dys == 1 | s3_8work12mths == 1
	replace b_employment = 0 if s3_7work7dys == 0 & s3_8work12mths == 0

	label define employment  0 "Did not work" 1 "Worked, regardless of payment", replace
	label values b_employment employment
	label variable b_employment "Worked in the last 12 months"

	gen byte b_paid_employment = .
	replace b_paid_employment = 1 if b_employment == 1 & inlist(s3_10paymnt, 1, 2, 3)
	replace b_paid_employment = 0 if b_employment == 0 | (b_employment == 1 & s3_10paymnt == 4)
	label define paid_employment ///
		0 "Did not work or worked without payment" ///
		1 "Worked for cash or in-kind payment", replace
	label values b_paid_employment paid_employment
	label variable b_paid_employment "Paid work in the last 12 months"

//4. influence of religion - HOLD whether to use this or not 
	gen b_religion_fp_noimpact = (s3_14influence == 1) if s3_14influence<. 
	label define religion_fp_noimpact 1 "never influence decisions you make about fp" 0 "somewhat, often/frequently, always"
	label values b_religion_fp_noimpact religion_fp_noimpact
	label variable b_religion_fp_noimpact "Religion DOES NOT infuence the decisions you make about fp"

//5. age at first sexual intercourse less than 18 years old -- excluded 0 years (age 6-10 doesn't make a lot of sense either but included)
	gen byte b_firstsex_age18above = .
	replace b_firstsex_age18above = 0 if inrange(s10_4age, 1, 17)
	replace b_firstsex_age18above = 1 if inrange(s10_4age, 18, 87)

	label define firstsex_age18above 1 "had first sex at age 18 or above" 0 "had first sex below age 18"
	label values b_firstsex_age18above firstsex_age18above
	label variable b_firstsex_age18above "Age at first sex at age 18 or above"		
	
//6. age at first cohabitation (rough estiation: 2401 obs)
	gen age_cohab_approx = (s10_3startliving - s1_2dobyr) 

	gen byte b_agecohab = .
	replace b_agecohab = 0 if age_cohab_approx > 0 & age_cohab_approx < 18
	replace b_agecohab = 1 if  age_cohab_approx >= 18 & age_cohab_approx < .
	label define b_agecohab ///
		0 "First cohabitation before age 18" ///
		1 "First cohabitation at age 18 or older", replace
	label values b_agecohab b_agecohab
	label variable b_agecohab "First cohabitation at age 18 or older"
 * some minus values became . since it doesn't make sense that women lived with their partner before she was born 
	
	
****** women's instruments are available for social empowerment, self efficacy, empowerment ******* 

//knowledge and awareness of rights 
** first recode the variable into same scale (higher - more knowledgeable)

* Define value label once
label define scale 1 "strongly disagree" 2 "disagree" 3 "neither agree nor disagree" 4 "agree" 5 "strongly agree", replace
label define yesno 0 "No" 1 "Yes", replace

* Loop through the variables
foreach var in s12_2kenya s12_3kisumu s12_4private s12_5complain s12_7complainto s12_8answer {
    clonevar `var'_re = `var'
    recode `var'_re (1=5) (2=4) (3=3) (4=2) (5=1)
    label values `var'_re scale
}
* s12_1age coded reversly already (negative question -- no need to recode the labels)

* making it binary varialbes 
foreach var in s12_1age s12_2kenya_re s12_3kisumu_re s12_4private_re s12_5complain_re s12_6quality s12_7complainto_re s12_8answer_re {
    clonevar b_`var' = `var'
    recode b_`var' (1=0) (2=0) (3=0) (4=1) (5=1)
    label values b_`var' yesno
}


//overall self-efficacy for participation 
label define scale2 1 "not at all sure" 2 "not sure" 3 "neither sure nor not sure" 4 "sure" 5 "completely sure", replace

foreach var in s12_9family s12_10want s12_11hhduties s12_12express s12_13notagree s12_14most s12_15fairly s12_16consider s12_17women s12_18entitlements  {
    clonevar `var'_re = `var'
    recode `var'_re (1=5) (2=4) (3=3) (4=2) (5=1)
    label values `var'_re scale2
}


* making it binary varialbes 
foreach var in s12_9family_re s12_10want_re s12_11hhduties_re s12_12express_re s12_13notagree_re s12_14most_re s12_15fairly_re s12_16consider_re s12_17women_re s12_18entitlements_re {
    clonevar b_`var' = `var'
    recode b_`var' (1=0) (2=0) (3=0) (4=1) (5=1)
    label values b_`var' yesno
}


//collective efficacy 
* Loop through the variables
foreach var in s12_19wellbeing s12_20treated s12_21obtain s12_22health {
    clonevar `var'_re = `var'
    recode `var'_re (1=5) (2=4) (3=3) (4=2) (5=1)
    label values `var'_re scale2
}


foreach var in s12_19wellbeing_re s12_20treated_re s12_21obtain_re s12_22health_re {
    clonevar b_`var' = `var'
    recode b_`var' (1=0) (2=0) (3=0) (4=1) (5=1)
    label values b_`var' yesno
}

 
****** women's instruments are available for empowerment to seek care ******* 

//related variables: s12_17women s12_18entitlements (can seek care even if they expect that tehy are not treated respectfully, or )

****** women's instruments are available for empowerment to social participation and collective action  ******* 
// s12_23womgrp s12_24help s12_25improve

//count 
 * econ: b_employment, b_paid_employment
	 egen b_economic = rowtotal(b_employment b_paid_employment),m
	 replace b_economic = b_economic/2
	 
	 egen b_lifecourse = rowtotal(b_agecohab b_firstsex_age18above),m 
	  //rowmean doesn't count missing. if one has only one value, it will give us 1 
	 replace b_lifecourse = b_lifecourse/2
	 
	 egen b_social_mobility = rowtotal(b_s12_9family_re b_s12_10want_re b_s12_11hhduties_re),m
	 replace b_social_mobility = b_social_mobility/3
	 
	 egen b_social_expression = rowtotal(b_s12_12express_re b_s12_13notagree_re b_s12_14most_re b_s12_15fairly_re ///
			b_s12_16consider_re),m
	 replace b_social_expression = b_social_expression/5

	 egen b_social_collectivity = rowtotal(b_s12_19wellbeing_re b_s12_20treated_re b_s12_21obtain_re b_s12_22health_re),m
	 replace b_social_collectivity = b_social_collectivity/4
	 egen b_social_action =rowtotal(s12_23womgrp s12_24help s12_25improve),m
	 replace b_social_action = b_social_action/3
	 egen b_health_seeking =rowtotal(b_s12_17women_re b_s12_18entitlements_re b_religion_fp_noimpact),m
	replace b_health_seeking = b_health_seeking/3

gen b_social_total = ///
    (b_social_mobility + b_social_expression + ///
     b_social_collectivity + b_social_action)/4

	* excluding religion factor 
	egen b_health_seeking_withoutreligion =rowtotal(b_s12_17women_re b_s12_18entitlements_re),m
	replace b_health_seeking_withoutreligion = b_health_seeking_withoutreligion/2  
	
//average each component again 
	gen norm_edu = b_secondary*100 
	gen norm_economic = b_economic*100 
	gen norm_lifecourse = b_lifecourse*100 
	gen norm_social_mobility = b_social_mobility*100
	gen norm_social_expression = b_social_expression*100
	gen norm_social_collectivity = b_social_collectivity*100
	gen norm_social_action = b_social_action*100
	gen norm_health_seeking = b_health_seeking*100 
	gen norm_social_total = b_social_total*100 
	gen norm_health_seek_noreligion = b_health_seeking_withoutreligion*100

	gen b_empowerment = ///
		(b_secondary + b_economic + b_lifecourse + ///
		 b_social_mobility + b_social_expression + ///
		 b_social_collectivity + b_social_action + ///
		 b_health_seeking)/8

	gen b_empowerment_social_sum = ///
		(b_secondary + b_economic + b_lifecourse + ///
		 b_social_total + b_health_seeking)/5

* sensitivity - empowerment (no lifecourse (incomplete obs) and religion factor in health seeking dimension)
	gen b_empowerment_alter = ///
		(b_secondary + b_economic + b_social_total + ///
		 b_health_seeking_withoutreligion)/4

/*egen norm_empowerment = rowmean(norm_edu norm_economic norm_lifecourse norm_social_mobility norm_social_expression norm_social_collectivity norm_social_action norm_health_seeking)
egen norm_empowerment_social_sum = rowmean(norm_edu norm_economic norm_lifecourse norm_social_total norm_health_seeking)
*/

								 *******************************************************  
								 ********** Outcome 0: using any contraceptive methods ** 
								 *******************************************************  
								 
** Variable : any current use, or any modern use 
clonevar current_fp = s5_1fpusage 

 * another construction: not currently using the fp, but had used before 
clonevar previous_fp = s5_4fpprevious
 	
//any experience of fp 
	gen byte any_fpuse = .
	replace any_fpuse = 1 if current_fp == 1 | previous_fp == 1
	replace any_fpuse = 0 if current_fp == 0 & previous_fp == 0

	label define any_fpuse ///
		0 "Never used FP" ///
		1 "Currently or previously used FP", replace
	label values any_fpuse any_fpuse
	label variable any_fpuse "Ever used FP"

/*among contraceptive users, female vs. couple methods 
gen female_methods = inlist(MainMethod,7,8,4,5,6,3) if MainMethod<.
	label variable female_methods "(users) female-decisive methods"
*/
								 *******************************************************  
								 ********** Outcome 0.1: place of seeking FP care ** 
								 *******************************************************  
	
//place of seeking care : among private vs. public or in-county/outside of county (among current users)
** out of 2484, 1315 current users and 941 knows fp name 

clonevar current_fp_name = s5_11afpfacname_pl
clonevar ever_fp_name = s6_0bfacname
clonevar ever_fp_type = s6_0atype //someone who ever visited fp, fac type 
clonevar ever_public_visit = s8_13facname 

* -------------------------------------------------------
* CHECK: How many current FP users do we start with?
* -------------------------------------------------------
count if current_fp == 1                          // 1315
count if current_fp == 1 & !missing(current_fp_name)  // 941
count if current_fp == 1 &  missing(current_fp_name)  // need to fill in - 374 

* -------------------------------------------------------
* STEP 1: Private source → assign 99999
* -------------------------------------------------------
replace current_fp_name = 99999 if missing(current_fp_name) ///
    & inlist(s5_8fpobtainlast, 6,7,8,11,12,13,14,16,17,19,21,7777,77777)    // 99 (dont know) as missing 
count if current_fp == 1 & missing(current_fp_name)   // remaining after step 1 : 78 obs 

* -------------------------------------------------------
* STEP 2: Fill from ever_fp_name (s6_0bfacname) assume that current users used same fac before 
* -------------------------------------------------------
replace current_fp_name = ever_fp_name ///
    if missing(current_fp_name) & current_fp == 1
count if current_fp == 1 & missing(current_fp_name)   // remaining after step 2: 76

* -------------------------------------------------------
* STEP 3: Fill from ever_public_visit (s8_13facname)
* -------------------------------------------------------
replace current_fp_name = ever_public_visit ///
    if missing(current_fp_name) & current_fp == 1
count if current_fp == 1 & missing(current_fp_name)   // remaining after step 3: 20 

replace current_fp_name = 99999 if missing(current_fp_name) & missing(ever_fp_name) & current_fp == 1 & ever_fp_type ==2 //if currently using fp but missing in facility names, i assume they used same facility before (at least they know the specific types)

** make current_fp_type variables 
gen current_fp_type =.
replace current_fp_type = 1 if current_fp_name < 88888 & !missing(current_fp_name)  & current_fp ==1 
replace current_fp_type = 2 if current_fp_name == 99999 & current_fp_name<. & current_fp ==1 
replace current_fp_type = 3 if current_fp_name == 88888 & current_fp_name<. & current_fp ==1 
	label define current_fp_type 1 "Public, in Kisumu" 2 "Any private" 3 "Outside of Kisumu"
	label values current_fp_type current_fp_type
	label variable current_fp_type "types of facilities for current users"
 	
** total current fp users = 1315 
** among those, only 1296 people can be matched with types of facilities 
** about 889 used fp in public facilities  
	
								 *******************************************************  
								 ********** Outcome 1: aligned/misaligned care ********* 
								 *******************************************************  

** Variable contruction reference: Brook et al, 2025. BMJ PUBLIC HEALTH 
								 
	// FP use misalignment
	gen byte misaligned_use = .

	// Nonusers: wants FP = misaligned; does not want FP = aligned
	replace misaligned_use = 0 if s5_1fpusage == 0 & s5_2fpwish == 0
	replace misaligned_use = 1 if s5_1fpusage == 0 & s5_2fpwish == 1

	// Users: glad to use FP = aligned; not glad = misaligned
	replace misaligned_use = 0 if s5_1fpusage == 1 & s5_3fpglad == 1
	replace misaligned_use = 1 if s5_1fpusage == 1 & s5_3fpglad == 0

	label define misaligned_use 0 "Aligned" 1 "Misaligned", replace
	label values misaligned_use misaligned_use
	label variable misaligned_use "FP use misalignment"

	// Reverse indicator
	gen byte aligned_use = 1 - misaligned_use

	label define aligned_use 0 "Misaligned" 1 "Aligned", replace
	label values aligned_use aligned_use
	label variable aligned_use "FP use alignment"	
	
//2. non-preferred_contracpeitve method users - individual measures, current contraceptive users 
	gen nonpreferred_fpusers = .  
	replace nonpreferred_fpusers = 1 if (s5_1fpusage == 1 &  s7_16prefer == 1)   // using fp, but wanted other methods 
	replace nonpreferred_fpusers = 0 if (s5_1fpusage == 1 &  s7_16prefer == 0)  // using fp, but dont want other methods 

	label define preference 0 "using preferred methods" 1 "not using preferred methods"
	label values nonpreferred_fpusers preference
	label variable nonpreferred_fpusers "(only contracpetive users) currently using a fp but dont use preferred methods "

//3. categorical measure of misaligned contracpeitve use and non-preffered use among users  

	gen cat_misaligned = . 
	replace cat_misaligned = 1 if (s5_1fpusage == 1 &  s5_3fpglad == 1 &  s7_16prefer == 0)  // using fp, glad, dont want other methods 
	replace cat_misaligned = 2 if (s5_1fpusage == 1 &  s5_3fpglad == 1 &  s7_16prefer == 1) // using fp, glad, but wanted other methods 
	replace cat_misaligned = 3 if (s5_1fpusage == 1 &  s5_3fpglad == 0 &  s7_16prefer == 0) // using fp, not glad, but not wanted other methods 
	replace cat_misaligned = 4 if (s5_1fpusage == 1 &  s5_3fpglad == 0 &  s7_16prefer == 1) // using fp, not glad, but wanted other methods 
	
	label define cat_misaligned 1 "aligned, preferred" 2 "aligned, non-preferred" 3 "misaligned, preferred" 4 "misaligned, non-preferred"
	label values cat_misaligned cat_misaligned
	label variable cat_misaligned "(only fp users) cat measure of misaligned contracpeitve use and non-preffered use among users"

//4. aligned vs. others measure 
	gen b_aligned_preferred = inlist(cat_misaligned, 1) if cat_misaligned<.
	label define b_aligned_preferred 0 "misaligned" 1 "aligned-preferred"
	label values b_aligned_preferred b_aligned_preferred
	label variable b_aligned_preferred "(only fp users) aligned, preferred measure of misaligned contracpeitve use"

// * Generate a new variable for the four distinct outcomes
// gen current_alignment_cat = .
// replace current_alignment_cat = 1 if current_fp == 1 & misaligned_use == 0
// replace current_alignment_cat = 2 if current_fp == 1 & misaligned_use == 1
// replace current_alignment_cat = 3 if current_fp == 0 & misaligned_use == 0
// replace current_alignment_cat = 4 if current_fp == 0 & misaligned_use == 1
//
// * Add labels to make the output easy to read
// label define current_alignment_cat 1 "Aligned User" 2 "Misaligned User" 3 "Aligned Non-User" 4 "Misaligned Non-User"
// label values current_alignment_cat current_alignment_cat 
 
// // PCA
//
// pca s12_1age s12_2kenya_re s12_3kisumu_re  s12_4private_re s12_5complain_re s12_6quality s12_7complainto_re s12_8answer_re s12_9family_re s12_10want_re s12_11hhduties_re s12_12express_re s12_13notagree_re s12_14most_re s12_15fairly_re s12_16consider_re s12_17women_re s12_18entitlements_re s12_19wellbeing_re s12_20treated_re s12_21obtain_re s12_22health_re, components(3) 
//
// predict s1, score

//Rotation cleans up the loading table to achieve a "simple structure," which has two main goals: Each variable should be strongly related to only one factor. Each variable should be weakly related (near zero) to all other factors. What it does: The name comes from VARIance MAXimization. It works by maximizing the variance of the loadings within each factor. In simple terms, it "pushes" the loadings to be either very high or very low, which gets rid of those confusing medium-sized cross-loadings. Key Feature: Varimax is an orthogonal rotation. This means it keeps the resulting factors uncorrelated (or independent) from each other. This is a useful feature because it means your "Social Agency" index and your "Access to Well-being" index are measuring truly distinct concepts.
// Promax is an oblique rotation method. Unlike Varimax, which forces your factors to be completely independent, Promax allows them to be correlated. You should use Promax when you have a good theoretical reason to believe your underlying concepts are related to each other. For example, in your case, it's plausible that a woman's "Social Agency" (Factor 1) is positively correlated with her "Access to Well-being" (Factor 2). A woman with more agency might be better able to access resources. Promax allows your model to capture this real-world relationship. Think of it like a Venn diagram. Varimax (orthogonal) forces the two circles to be separate, while Promax (oblique) allows them to overlap.


//how to construct different "dimensions" of empowerment? 
// 1. adding up as total score 
// 2. adding up but make it binary for each questions 
// 3. overall index or seperate and run seperate regression? Todd: A woman's empowerment score in a given dimension is calculated as the mean proportion of empowerment indicators she experienced across domains within each dimension of empowerment. (min-max normalization)

/*gen current_rank_1 = (current_fp_name == s8_4facname1_1)
replace current_rank_1 = s8_6a_rank1 if current_rank_1 == 1 

gen current_rank_2 = (current_fp_name == s8_4facname1_2)
replace current_rank_2 = s8_6b_rank2 if current_rank_2 == 1 

gen current_rank_3 = (current_fp_name == s8_4facname1_3)
replace current_rank_3 = s8_6c_rank3 if current_rank_3 == 1 

egen current_fac_ranking = rowmax(current_rank_1 current_rank_2 current_rank_3)
//replace current_fac_ranking=. if (s8_6a_rank1==. & s8_6b_rank2==. & s8_6c_rank3==.)

gen b_perceived_fac_best = (current_fac_ranking == 1) if current_fac_ranking<.
*/

// Match only observed facility IDs among current users
forvalues j = 1/3 {
    gen byte current_match_`j' = ///
        current_fp == 1 & ///
        !missing(current_fp_name, s8_4facname1_`j') & ///
        current_fp_name == s8_4facname1_`j'
}

// Extract rank only for a matching facility
gen current_rank_1 = s8_6a_rank1 if current_match_1 == 1
gen current_rank_2 = s8_6b_rank2 if current_match_2 == 1
gen current_rank_3 = s8_6c_rank3 if current_match_3 == 1

// Count matches; inspect duplicate matches before assigning a rank
egen current_fac_matches = rowtotal( ///
    current_match_1 current_match_2 current_match_3)

egen current_fac_ranking = rowmax( ///
    current_rank_1 current_rank_2 current_rank_3)

replace current_fac_ranking = . if current_fac_matches != 1

// Best-ranked facility: assumes rank 1 means best
gen byte b_perceived_fac_best = ///
    (current_fac_ranking == 1) if inlist(current_fac_ranking, 1, 2, 3)

replace b_perceived_fac_best = 0 if ///
    current_fp == 1 & current_fp_type == 1 & ///
    missing(b_perceived_fac_best)	//ranking was not identified 
	
label define perceived_best 0 "Not ranked first (rank exists) OR Not even listed in the ranking" 1 "Ranked first", replace
label values b_perceived_fac_best perceived_best

// Identify outside-Kisumu cases and remaining multiple matches
gen byte current_outside = (current_fp_name == 88888) ///
    if current_fp == 1

gen byte current_multiple = (current_fac_matches > 1) ///
    if current_fp == 1 & current_outside == 0

// Outside Kisumu: leave ranking and best-facility indicator missing
replace current_fac_ranking = . if current_outside == 1
replace b_perceived_fac_best = . if current_outside == 1

// Remaining multiple matches: any matching rank 1 means best
replace b_perceived_fac_best = 1 if current_multiple == 1 & ///
    (current_rank_1 == 1 | current_rank_2 == 1 | current_rank_3 == 1)

replace b_perceived_fac_best = 0 if current_multiple == 1 & ///
    (inlist(current_rank_1, 2, 3) | ///
     inlist(current_rank_2, 2, 3) | ///
     inlist(current_rank_3, 2, 3)) & ///
    !(current_rank_1 == 1 | current_rank_2 == 1 | current_rank_3 == 1)
 
** make indicator for those who knoews where to use, and planning to use contraception, but ranked private facility as top 
** based on the code book, facility name 66666 is private facility
** so I'm finding observation where b_perceived_fac_best == 0 but current_fp name == 99999 and first ranking is 66666 : meaning that people
** uses private facility and rank them as first one (but this woudl not affect the result, since we are confining those who uses public facilities as a current visiting facility)

save "M:\개인자료\analysis_UNC\data\clean_women_261119.dta", replace  //unique id 2484 

								 *******************************************************  
								 ********** Facility level data ************************ 
 								 ******************************************************* 
		
clear all 
 
preserve 
use "M:\개인자료\analysis_UNC\data\safi-fp_baseline_uav-facility_public.dta", clear   
 
egen count_supply_available = rowtotal(un_s2_3a_oralpill un_s2_3b_progestin un_s2_3c_econtrac un_s2_3d_mcondom un_s2_3e_fcondom un_s2_3f_injectables un_s2_3g_implant un_s2_3h_iud un_s2_3i_sdm),m

sum count_supply_available,d
gen supply_available_50 = (count_supply_available>=5) if count_supply_available<. // mean:  5.007407

sum count_supply_available,d
gen supply_available_75 = count_supply_available >= r(p75)

clonevar current_fp_name = facility_id  //for merge 

* availability of electricity, water, duty roster (2 facilities - no obs 1 / not open 1 )
egen basic_facility = rowtotal(un_s2_3j_elec  un_s2_3k_water un_s2_3l_roster ),m
recode basic_facility (1/2=0) (3=1) 

gen fa_level_pl =. 
replace fa_level_pl = 0 if (facility_type == 2 | facility_type == 3) & facility_type<.
replace fa_level_pl = 1 if facility_type > 3 & facility_type<. 
	label define fa_level_pl 0 "primary" 1 "secondary"
	label values fa_level_pl fa_level_pl
	label variable fa_level_pl "primary vs. secondary"

clonevar fa_type_pl = facility_type

keep current_fp_name fa_level_pl fa_type_pl subcounty urban_rural un_s1_5time un_s2_1scharter un_s2_2charterclear un_s2_3a_oralpill un_s2_3b_progestin un_s2_3c_econtrac un_s2_3d_mcondom un_s2_3e_fcondom un_s2_3f_injectables un_s2_3g_implant un_s2_3h_iud un_s2_3i_sdm un_s2_3j_elec un_s2_3k_water un_s2_3l_roster   NumberOfProviders count_supply_available supply_available_50 basic_facility supply_available_75

save "M:\개인자료\analysis_UNC\data\facility_merge.dta", replace  
restore 								 
								 
								 
								 *******************************************************  
								 ********** Outcome 2: Quality of care for FP ********** 
								 *********************** MC baseline ****************** 
								 *******************************************************  
clear all 

use "M:\개인자료\analysis_UNC\data\safi-fp_baseline_mystery_client_public.dta", clear //411 obs, unique facility id = 137 (average 3 visits per facilities)

drop if s1_2provabsent == 1 //("facilility closed for the entire day")
// facility type : 83% - primary healthcare facilities (10 obs deleted)
//drop unique_id

clonevar current_fp_name = facility_id
clonevar facility_type_mc = facility_type
gen facility_type_secondary = (facility_type_mc == 4| facility_type_mc == 5) if facility_type_mc<. 	


merge m:1 current_fp_name using "M:\개인자료\analysis_UNC\data\facility_merge.dta" 
keep if _merge == 3   
drop _merge 

 //   Result                           # of obs.
 //   -----------------------------------------
 //   not matched                             1
 //       from master                         0  (_merge==1)
 //       from using                          1  (_merge==2)
 //    matched                               401  (_merge==3)
 //   -----------------------------------------

 
/* preserve
    describe, replace clear

    export excel name varlab type vallab ///
        using "M:\개인자료\analysis_UNC\mystery_client_codebook.xlsx", ///
        sheet("Variables") firstrow(variables) replace
restore

preserve
    uselabel, clear

    export excel lname value label ///
        using "M:\개인자료\analysis_UNC\mystery_client_codebook.xlsx", ///
        sheet("Response_codes", replace) firstrow(variables)
restore
*/
 
** currently 18 items 

// pre-survey before treatment (including clinical things) - 7 items 
clonevar b_opening_ontime = s1_1open 
clonevar b_measure_weight = s1_8weight
clonevar b_measure_bp = s1_9bloodp
clonevar b_ask_history = s1_10history
clonevar b_ask_prefer_methods = s1_13preffmethod
clonevar b_assign_prefer_methods = s1_14assmethod

gen b_assign_any_methods = (s1_14assmethod == 1 | s1_16method == 1) if s1_14assmethod<. | s1_16method<.
	label define assign_any_methods_lb 0 "No" 1 "Yes (either preferred or any methods)"
	label values b_assign_any_methods assign_any_methods_lb
	label variable b_assign_any_methods "received any contraceptive methods"
	
//suggest more than 1 modern methods (suggest multiple options)
egen n_modern = rowtotal(s1_12memethod_1 s1_12memethod_2 s1_12memethod_3 ///
    s1_12memethod_4 s1_12memethod_5 ///
    s1_12memethod_8 s1_12memethod_9 s1_12memethod_10 s1_12memethod_11), missing
	
gen modern_multiple_suggest = (n_modern >= 2) if !missing(n_modern)
 	label define modern_multiple_suggest 0 "not suggested all or only suggested 1 modern, or only suggested traditional methods" 1 "any modern methods more than 2 was suggested"
	label values modern_multiple_suggest modern_multiple_suggest
	label variable modern_multiple_suggest "provider suggested mc about more than 2 options"

//informed choice counseling  - 3 items 
clonevar b_sideeffect = s2_1sideeffects
recode b_sideeffect (.=0) if b_assign_any_methods == 0 //assuming that those havne't received any fp did not hear about any side effects 
	label define b_sideeffect 0 "not told sidedeffects" 1 "told sidedeffects"
	label values b_sideeffect b_sideeffect
	label variable b_sideeffect "provider tell mc about side effects to expect"

clonevar b_switch = s2_4switching
recode b_switch (.=0) if b_assign_any_methods == 0  //assuming that those havne't received any fp did not hear about any side effects 
	label define b_switch 0 "not told switch after sidedeffects" 1 "told to switch methods" 
	label values b_switch b_switch
	label variable b_switch "provider tell mc about switching methods after sidedeffects"
	
clonevar b_handleside = s2_3handleside
recode b_handleside (.=0) if b_sideeffect == 0  //assuming that those havne't received any fp did not hear about any side effects 
	label define b_handleside 0 "not told how to handle sidedeffects" 1 "told to handle sideeffects" 
	label values b_handleside b_handleside
	label variable b_handleside "provider tell mc about handling sidedeffects"
	
** s2_3handleside - having a weird skip patterns - maybe only asked to answer among those who answer having explained s2_1sideffect = yes? 

//respectful care - 6 items 
clonevar b_greet_respect = s3_1greet 
clonevar b_repgoals = s3_2repgoals 
clonevar b_question = s3_3question 
clonevar b_provquest = s3_4provquest 

gen b_noneof_disrespect = . 
	replace b_noneof_disrespect = 1 if s3_5prov_99 == 1 
	replace b_noneof_disrespect = 0 if s3_5prov_1 == 1 | s3_5prov_2 == 1 | s3_5prov_3 == 1 | s3_5prov_4 == 1 | s3_5prov_5 == 1 | s3_5prov_6 == 1
		label define b_respect 1 "not experienced any disrespectful action" 0 "shot/scold/thretend/insulted/laughed/others" 
		label values b_noneof_disrespect b_respect
		label variable b_noneof_disrespect "provider did not act disrespectfully"
				 
gen b_secure_privacy = . 
 	replace b_secure_privacy = 1 if s3_7privacy_99 == 1 
	replace b_secure_privacy = 0 if s3_7privacy_1 == 1 | s3_7privacy_2 == 1 | s3_7privacy_3 == 1 | s3_7privacy_4 == 1 | s3_7privacy_77 == 1  
		label define b_secure_privacy 1 "not experienced any violation of privacy" 0 "experienced violation of privacy" 
		label values b_secure_privacy b_secure_privacy
		label variable b_secure_privacy "provider did not violate the privacy"
				 	
//informal payment - 2 items 
gen b_publicprice = (s4_1price== 1) if s4_1price<.  
		label define b_publicprice 1 "price publicly announced" 0 "price NoT publicly announced" 
		label values b_publicprice b_publicprice
		label variable b_publicprice "price for fp was publically written"
				 	
gen b_no_informal_payment = . 
 	replace b_no_informal_payment = (s4_4howmuch == 0) if s4_4howmuch<. 
		label define b_no_informal_payment 1 "no payment" 0 "asked to pay" 
		label values b_no_informal_payment b_no_informal_payment
		label variable b_no_informal_payment "Provider requested no payment for method/services"
				 	
//counseling time above 75% (very skewed) - 1 items 
summarize dmMCSession, detail
gen tot_counselingtime_75pct = dmMCSession >= r(p75)
 		label define tot_counselingtime_75pct 1 "above 6 minutes" 0 "below 6 minutes" 
		label values tot_counselingtime_75pct tot_counselingtime_75pct
		label variable tot_counselingtime_75pct "total MCS session time excluding the wait times" 
		// assumed 10 missing obs are having zero counseling time 

//total wait time  
summarize dmWaitToSeeFP, detail
gen tot_wait_75pct = dmWaitToSeeFP < r(p75)
 		label define tot_wait_75pct 0 "135m or more" 1 "135m below" 
		label values tot_wait_75pct tot_wait_75pct
		label variable tot_wait_75pct "total wait time before seeing FP providers" 

//including facility-level indicators 
//egen qual_providers = rowtotal(modern_multiple_suggest b_measure_weight b_measure_bp b_ask_history b_ask_prefer_methods b_assign_prefer_methods b_sideeffect b_switch b_handleside b_greet_respect b_repgoals b_question b_provquest b_secure_privacy b_noneof_disrespect b_publicprice b_no_informal_payment tot_counselingtime_75pct tot_wait_75pct  b_opening_ontime supply_available_75),m		

generate supply_score = count_supply_available / 9

//only confine to provider level quality 
egen qual_providers = rowtotal(modern_multiple_suggest b_measure_weight b_measure_bp b_ask_history b_ask_prefer_methods b_sideeffect b_switch b_handleside b_greet_respect b_repgoals b_question b_provquest b_secure_privacy b_noneof_disrespect b_no_informal_payment tot_counselingtime_75pct tot_wait_75pct supply_score b_opening_ontime),m	

summarize qual_providers, meanonly
gen qual_providers_norm = (qual_providers - r(min)) / (r(max) - r(min))

egen qual_prov_mean = mean(qual_providers_norm), by(facility_id)

_pctile qual_prov_mean, p(75)
gen high_quality = qual_prov_mean > r(r1) if qual_prov_mean<.

 
/* check using factor analysis about readiness (open, elect, water, having rotation roaster, supplies)
factor b_opening_ontime un_s2_3j_elec un_s2_3k_water un_s2_3l_roster un_s2_3a_oralpill un_s2_3b_progestin un_s2_3c_econtrac un_s2_3d_mcondom un_s2_3e_fcondom un_s2_3f_injectables un_s2_3g_implant un_s2_3h_iud un_s2_3i_sdm, mineigen(1)
screeplot
predict f1 f2
*/

** Index for quality of care for FP : similar to empowerment 0-1 measure 
//facility-level index
*==============================================================
* FP quality-of-care index: provider obs -> facility level (0-1)
*==============================================================

* ---- item lists ----
local ready  b_opening_ontime un_s2_3a_oralpill un_s2_3b_progestin un_s2_3c_econtrac ///
             un_s2_3d_mcondom un_s2_3e_fcondom un_s2_3f_injectables un_s2_3g_implant  ///
             un_s2_3h_iud un_s2_3i_sdm un_s2_3j_elec un_s2_3k_water un_s2_3l_roster
local fp     modern_multiple_suggest b_measure_weight b_measure_bp b_ask_history ///
             b_ask_prefer_methods b_assign_prefer_methods
local mmi    b_sideeffect b_switch b_handleside
local resp   b_greet_respect b_repgoals b_question b_provquest b_secure_privacy b_noneof_disrespect
local transp b_publicprice b_no_informal_payment tot_counselingtime_75pct tot_wait_75pct

* ---- 0. checks ----
* all items exist and are binary (1 = better quality)
foreach v in `ready' `fp' `mmi' `resp' `transp' {
    capture confirm variable `v'
    if _rc {
        di as error "`v' not found"
        continue
    }
    capture assert inlist(`v', 0, 1, .)
    if _rc di as error "`v' is not 0/1"
}

* MC visits per facility (rows = mystery-client visits)
bysort current_fp_name: gen n_mc = _N
bysort current_fp_name: gen byte fac_tag = _n == 1
tab n_mc if fac_tag
count if fac_tag                 // 136 (1 facility excluded: closed)

* opening on time: facility = 1 only if ALL MC visits found it open on time
* (MCs reported opening time inconsistently; any "not on time" report -> 0)
bysort current_fp_name: egen fac_open_ontime = min(b_opening_ontime)
replace b_opening_ontime = fac_open_ontime
drop fac_open_ontime

* readiness items should be constant within facility
foreach v of local ready {
    qui bysort current_fp_name: egen _mn    = min(`v')
    qui bysort current_fp_name: egen _mx    = max(`v')
    qui bysort current_fp_name: egen _nmiss = total(missing(`v'))

    qui count if _mn != _mx
    if r(N) > 0 di as error "`v' varies within facility (" r(N) " rows)"

    qui count if _nmiss > 0 & _nmiss < n_mc
    if r(N) > 0 di as error "`v' partially missing within facility (" r(N) " rows)"

    drop _mn _mx _nmiss
}

* facilities with no audit data at all
list current_fp_name n_mc if fac_tag & missing(un_s2_3a_oralpill) // two facilities missing (20503, 22064)
count
 
* ---- 1. provider-level domain scores (share of items met) ----
egen q_ready  = rowmean(`ready')
egen q_fp     = rowmean(`fp')
egen q_mmi    = rowmean(`mmi')
egen q_resp   = rowmean(`resp')
egen q_transp = rowmean(`transp')

* optional: require at least half the items answered
* egen _nm = rownonmiss(`fp')
* replace q_fp = . if _nm < 3
* drop _nm

* ---- 2. collapse to facility level ----
collapse (mean) q_ready q_fp q_mmi q_resp q_transp ///
         (first) n_mc, by(current_fp_name)

isid current_fp_name
count                            // 136

* ---- 3. composite index: equal-weighted mean of 5 domains ----
gen quality = (q_ready + q_fp + q_mmi + q_resp + q_transp) / 5   // missing if any domain missing
* or, to allow partial: egen quality = rowmean(q_ready q_fp q_mmi q_resp q_transp)

* 0-100 versions
foreach v in q_ready q_fp q_mmi q_resp q_transp quality {
    gen `v'_100 = `v' * 100
}

label var q_ready   "Facility readiness (0-1)"
label var q_fp      "Clinical competency (0-1)"
label var q_mmi     "Informed choice counseling (0-1)"
label var q_resp    "Respectful care (0-1)"
label var q_transp  "Transparency & waiting time (0-1)"
label var quality   "FP quality-of-care index (0-1)"

* ---- 4. top-quartile facilities (computed across facilities) ----
summarize quality, detail
gen byte quality_top25 = quality >= r(p75) if !missing(quality)
tab quality_top25                // with N=41, ties can push this above 10-11

* ---- 5. save; keep facility_id for merging ----
save "M:\개인자료\analysis_UNC\data\fp_quality_facility.dta", replace
* later: merge m:1 facility_id using "fp_quality_facility.dta"

				                 *******************************************************  
								 **** Facility level data+MC ----- Women data merge ****
								 ******************************************************* 		

merge 1:m current_fp_name using "M:\개인자료\analysis_UNC\data\clean_women_261119.dta" 
drop _merge 
 
  
   // Result                           # of obs.
   //  -----------------------------------------
   // not matched                         1,604
   //     from master                         9  (_merge==1)
   //     from using                      1,595  (_merge==2)

   // matched                               889  (_merge==3)
   // -----------------------------------------


/*==============================================================================
  Person-Centered Family Planning (PCFP) index - Kenya
  Based on: Sudhinaraset M, Afulani PA, Diamond-Smith N, Golub G, Srivastava A.
            "Development of a Person-Centered Family Planning Scale in India and
            Kenya." Studies in Family Planning 2018;49(3):237-258.
            doi:10.1111/sifp.12069

  Kenya scale = 20 items, 2 subscales:
    A. Autonomy, respectful care & communication (14 items)
    B. Health facility environment (6 items)
  Plus three extra indices that are NOT part of PCFP but that the survey supports:
    C. Mistreatment (s6_22a*)
    D. Counseling / informed choice (s7_1-s7_5)
    E. Autonomy / freedom from provider pressure at last visit (s7_22-s7_25)

  !! STEP 0 IS REQUIRED: check the numeric codes and set the locals below.
==============================================================================*/

//# -----------------------------------------------------------------------
//# 0. CHECK CODES FIRST
//# -----------------------------------------------------------------------
label list yn                  // is No coded 0 or 2? set local NO below
label list s6_3timespent       // assumed 1=very short 2=a little long 3=somewhat long 4=very long
label list s6_19hygiene        // assumed 1=very clean 2=clean 3=dirty 4=very dirty
label list s6_15companion      // assumed 1=yes 2=no 88=DK

local YES 1
local NO  0                    // change to 2 if yn uses 1=Yes 2=No

capture label drop yn01
label define yn01 0 "No" 1 "Yes"

//# -----------------------------------------------------------------------
//# 1. RECODE ITEMS (1 = positive, 0 = negative, everything else = missing)
//# -----------------------------------------------------------------------
* Yes/No items: new name = raw name without "s6_<number>"
foreach v in s6_4intro s6_5byname s6_6respect s6_7friendly s6_8care      ///
             s6_9confiden s6_10decision s6_11language s6_12questions     ///
             s6_13feeling s6_14attention s6_16bestcare s6_17trust        ///
             s6_18enough s6_20water s6_21elec s6_22safety {
    local new = regexr("`v'", "^s6_[0-9]+", "")
    gen byte q_`new' = .
    replace  q_`new' = 1 if `v' == `YES'
    replace  q_`new' = 0 if `v' == `NO'
    label values q_`new' yn01
}

* Wait time: short (very short / a little long) = 1
gen byte q_timespent = .
replace  q_timespent = 1 if inlist(s6_3timespent, 1, 2)
replace  q_timespent = 0 if inlist(s6_3timespent, 3, 4)
label values q_timespent yn01

* Cleanliness: very clean / clean = 1
gen byte q_hygiene = .
replace  q_hygiene = 1 if inlist(s6_19hygiene, 1, 2)
replace  q_hygiene = 0 if inlist(s6_19hygiene, 3, 4)
label values q_hygiene yn01

* Companion (kept for descriptives, excluded from index)
gen byte q_companion = .
replace  q_companion = 1 if s6_15companion == 1
replace  q_companion = 0 if s6_15companion == 0
label values q_companion yn01

* Labels
la var q_timespent "Quality - Time Spent (1=Short Wait)"
la var q_intro     "Quality - Provider Introduced"
la var q_byname    "Quality - Called by Name"
la var q_respect   "Quality - Treated with Respect"
la var q_friendly  "Quality - Provider Friendly"
la var q_care      "Quality - Provider Showed Care"
la var q_decision  "Quality - Involved in Decision"
la var q_language  "Quality - Spoke in Understood Language"
la var q_questions "Quality - Allowed to Ask Questions"
la var q_feeling   "Quality - Asked How Feeling"
la var q_attention "Quality - Gave Full Attention"
la var q_bestcare  "Quality - Received Best Care"
la var q_trust     "Quality - Trusted Provider"
la var q_companion "Quality - Allowed Companion"
la var q_confiden  "Quality - Confidentiality Maintained"
la var q_enough    "Quality - Enough Staff"
la var q_hygiene   "Quality - Clean/Hygienic Facility"
la var q_water     "Quality - Water Available"
la var q_elec      "Quality - Electricity Available"
la var q_safety    "Quality - Felt Safe at Facility"


//# -----------------------------------------------------------------------
//# 2. QUALITY INDEX SCORES (Sudhinaraset et al. 2018, Table 3)
//#    q_companion excluded -> 19 items
//# -----------------------------------------------------------------------
local autonomy q_timespent q_intro q_byname q_respect q_friendly q_care ///
               q_decision q_language q_questions q_feeling q_attention  ///
               q_bestcare q_trust                                        // 13 items
local climate  q_confiden q_enough q_hygiene q_water q_elec q_safety     // 6 items
local total    `autonomy' `climate'                                      // 19 items

* Reliability
alpha `autonomy', item
alpha `climate',  item
alpha `total',    item

* Drop if re-running
capture drop q_autonomy_n q_climate_n q_total_n                 ///
             q_autonomy_mean q_climate_mean q_total_mean        ///
             q_autonomy_score q_climate_score q_total_score     ///
             b_autonomy_score b_climate_score b_total_score     ///
             b_total_score_equalwgt

* Number of answered items and means
egen q_autonomy_n    = rownonmiss(`autonomy')
egen q_climate_n     = rownonmiss(`climate')
egen q_total_n       = rownonmiss(`total')
egen q_autonomy_mean = rowmean(`autonomy')
egen q_climate_mean  = rowmean(`climate')
egen q_total_mean    = rowmean(`total')
tab q_total_n

* Sum scores (complete cases)
gen q_autonomy_score = q_autonomy_mean * 13 if q_autonomy_n == 13
gen q_climate_score  = q_climate_mean  * 6  if q_climate_n  == 6
gen q_total_score    = q_total_mean    * 19 if q_total_n    == 19
label variable q_autonomy_score "Quality Score - Autonomy and Respect (0-13)"
label variable q_climate_score  "Quality Score - Health Facility Climate (0-6)"
label variable q_total_score    "Quality Score - Overall Index (0-19)"

* Proportion scores (0-1)
gen b_autonomy_score = q_autonomy_mean if !missing(q_autonomy_score)
gen b_climate_score  = q_climate_mean  if !missing(q_climate_score)
gen b_total_score    = q_total_mean    if !missing(q_total_score)
label variable b_autonomy_score "Quality - Autonomy and Respect (proportion, 0-1)"
label variable b_climate_score  "Quality - Health Facility Climate (proportion, 0-1)"
label variable b_total_score    "Quality - Overall (proportion, 0-1)"

* Equal-weight index (each subscale counts 50%)
egen b_total_score_equalwgt = rowmean(b_autonomy_score b_climate_score)
replace b_total_score_equalwgt = . if missing(b_autonomy_score, b_climate_score)
label variable b_total_score_equalwgt "Quality - Overall, equal subscale weights (0-1)"

summarize q_*_score b_*

 
save "M:\개인자료\empowerment_analysis.dta", replace  
	