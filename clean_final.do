
/*==============================================================================
  PROJECT : SAFI-FP baseline - women's empowerment, FP quality of care, FP use
  FILE    : cleaning_reviewed.do
  PURPOSE : Build analysis variables from 3 data sources and merge them
              PART A. Women baseline        -> covariates, empowerment, outcomes
              PART B. Facility audit (UAV)  -> facility readiness items
              PART C. Mystery client (MC)   -> facility quality-of-care index
              PART D. Merge facility quality onto women
              PART E. Person-centred FP (PCFP) scale (women's own report)

  MARKERS used in this file
    [NOTE]  = analytic decision, kept as is, documented for the methods section

  Run the whole file top to bottom (locals disappear between partial runs).
==============================================================================*/
 

version 16
clear all
set more off

*------------------------------------------------------------------------------
* 0. PATHS
*------------------------------------------------------------------------------
global root  "M:\개인자료\analysis_UNC"
global data  "$root\data"

global f_women     "$data\safi-fp_baseline_women_public.dta"
global f_facility  "$data\safi-fp_baseline_uav-facility_public.dta"
global f_mc        "$data\safi-fp_baseline_mystery_client_public.dta"

global out_women   "$data\clean_women.dta"
global out_fac     "$data\facility_merge.dta"
global out_quality "$data\fp_quality_facility.dta"
global out_final   "$root\empowerment_analysis.dta"


********************************************************************************
********************************************************************************
**                                                                            **
**                       PART A. WOMEN BASELINE                               **
**                                                                            **
********************************************************************************
********************************************************************************
use "$f_women", clear


/* Optional: export codebook (run once)
preserve
    describe, replace clear
    export excel name varlab type vallab using "$root\codebook.xlsx", ///
        sheet("Variables") firstrow(variables) replace
restore
preserve
    uselabel, clear
    export excel lname value label using "$root\codebook.xlsx", ///
        sheet("Response_codes", replace) firstrow(variables)
restore
*/


*==============================================================================
* A1. CONTROL VARIABLES
*==============================================================================
		
*--- A1.1 Age and age group ---------------------------------------------------
		clonevar age =  s1_3respage  
		egen age_cat = cut(age), at(15, 20, 25, 30, 35, 99)
		label define age_cat_label 15 "15-19" 20 "20-24" 25 "25-29" 30 "30-34" 35 "35 and above"
		label values age_cat age_cat_label
		label variable age_cat "Age Category"
			
*--- A1.2 Household wealth (PCA on assets, following Kenya DHS 2022) ----------				
global asset_vars ///
    s2_1elect s2_2agri s2_3help s2_4a_bicycle s2_4b_motorcycle s2_4c_cart ///
    s2_4d_motorvehicle s2_4e_motorboat s2_4f_clock s2_4g_radio s2_4h_tv ///
    s2_4i_mobphone s2_4j_tablet s2_4k_fridge s2_4l_kerostove s2_4m_charcoalstove ///
    s2_4n_electricstove s2_4o_electricfan s2_4p_mosquitonet s2_4q_mattress ///
    s2_4r_bed s2_4s_blanket s2_4t_tablet s2_4u_keroslamp s2_4v_torch ///
    s2_4w_sewmachine s2_4x_sofa s2_4y_computer s2_4z_electriciron ///
    s2_4aa_charcoaliron s2_4bb_musicsystem s2_4cc_dvdplayer

summarize $asset_vars                       //  
		
pca $asset_vars, components(1)
predict wealth_score, score
label variable wealth_score "Wealth score (1st principal component)"

xtile wealth_quintile = wealth_score, nq(5)
label define quintile_lbl 1 "Poorest" 2 "Poorer" 3 "Middle" 4 "Richer" ///
                          5 "Richest", replace
label values wealth_quintile quintile_lbl
label variable wealth_quintile "Wealth quintile"
 
*--- A1.3 Facility close to work or home (s5_14, s5_15) ------------------------
* [CHECK] if s5_15fachome == 88 (DK) the woman stays missing - intended?
gen byte distance_close = .
replace distance_close = 1 if s5_14facwork == 1 | s5_15fachome == 1
replace distance_close = 0 if s5_15fachome == 0 & inlist(s5_14facwork, 0, 88)
label define distance_close_lbl 0 "No" 1 "Yes", replace
label values distance_close distance_close_lbl
label variable distance_close "FP facility close to work or home"      // [FIX] added

*--- A1.4 Number of living children -------------------------------------------
clonevar LivingChildren_re = LivingChildren
replace LivingChildren_re = 0 if EverGivenBirth == 0
label variable LivingChildren_re "Number of living children (0 if never gave birth)" 
//zero includes gave birth but dead, also never gave birth 
		
*==============================================================================
* A2. EMPOWERMENT ITEMS - EDUCATION, ECONOMIC, LIFE COURSE, RELIGION
*==============================================================================

*--- A2.1 Years of education ---------------------------------------------------
gen tot_edu_years = .
replace tot_edu_years = 0 if s3_1attschool == 0
replace tot_edu_years = s3_3primary ///
    if s3_1attschool == 1 & s3_2highestlvl == 1 & inrange(s3_3primary, 1, 8)
replace tot_edu_years = 8 + s3_4secondary ///
    if s3_1attschool == 1 & s3_2highestlvl == 3 & inrange(s3_4secondary, 1, 6)
replace tot_edu_years = 15 if s3_1attschool == 1 & inlist(s3_2highestlvl, 4, 5)
replace tot_edu_years = 12 if s3_1attschool == 1 & s3_2highestlvl == 2
* [NOTE] level 2 (post-primary/vocational) set to 12 years as an approximation

label define tot_edu_years 15 "15+ years", replace
label values tot_edu_years tot_edu_years
label variable tot_edu_years "Years of education (truncated after secondary)"

*--- A2.2 Secondary education (binary) -----------------------------------------
* [NOTE] code 77 (Other) is counted as secondary or higher
clonevar cat_edu_level = s3_2highestlvl
gen byte b_secondary = inlist(cat_edu_level, 3, 4, 5, 77)
label define secondary_lbl 1 "Attended secondary or higher" ///
                           0 "None/primary/post-primary vocational", replace
label values b_secondary secondary_lbl
label variable b_secondary "Had secondary education"
	
*--- A2.3 Employment: worked in the last 12 months -----------------------------
gen byte b_employment = .
replace b_employment = 1 if s3_7work7dys == 1 | s3_8work12mths == 1
replace b_employment = 0 if s3_7work7dys == 0 & s3_8work12mths == 0
label define employment 0 "Did not work" 1 "Worked, regardless of payment", replace
label values b_employment employment
label variable b_employment "Worked in the last 12 months"

*--- A2.4 Paid employment ------------------------------------------------------
gen byte b_paid_employment = .
replace b_paid_employment = 1 if b_employment == 1 & inlist(s3_10paymnt, 1, 2, 3)
replace b_paid_employment = 0 if b_employment == 0 | (b_employment == 1 & s3_10paymnt == 4)
label define paid_employment 0 "Did not work or worked without payment" ///
                             1 "Worked for cash or in-kind payment", replace
label values b_paid_employment paid_employment
label variable b_paid_employment "Paid work in the last 12 months"

*--- A2.5 Religion does not influence FP decisions -----------------------------
gen byte b_religion_fp_noimpact = (s3_14influence == 1) if !missing(s3_14influence)
label define religion_fp_noimpact 1 "Never influences FP decisions" ///
                                  0 "Somewhat/often/always", replace
label values b_religion_fp_noimpact religion_fp_noimpact
label variable b_religion_fp_noimpact "Religion does NOT influence FP decisions"

*--- A2.6 Age at first sex 18+ -------------------------------------------------
gen byte b_firstsex_age18above = .
replace b_firstsex_age18above = 0 if inrange(s10_4age, 1, 17)
replace b_firstsex_age18above = 1 if inrange(s10_4age, 18, 87 )  
label define firstsex_age18above 1 "First sex at 18 or above" ///
                                 0 "First sex below 18", replace
label values b_firstsex_age18above firstsex_age18above
label variable b_firstsex_age18above "Age at first sex 18 or above"

** refuse to answer / DK - 88 as missing 
	
*--- A2.7 Age at first cohabitation 18+ (approximate) --------------------------
* [CHECK] s10_3startliving / s1_2dobyr may have DK codes (e.g. 9998); check:
*         summarize s10_3startliving s1_2dobyr
gen age_cohab_approx = s10_3startliving - s1_2dobyr
gen byte b_agecohab = .
replace b_agecohab = 0 if age_cohab_approx > 0  & age_cohab_approx < 18
replace b_agecohab = 1 if age_cohab_approx >= 18 & age_cohab_approx < .
* [NOTE] negative / zero values left missing (cohabitation before birth)
label define b_agecohab 0 "First cohabitation before 18" ///
                        1 "First cohabitation at 18 or older", replace
label values b_agecohab b_agecohab
label variable b_agecohab "First cohabitation at 18 or older"
	
*==============================================================================
* A3. EMPOWERMENT ITEMS - RIGHTS, SELF-EFFICACY, COLLECTIVE EFFICACY
*     Step 1: reverse 5-point scales so that higher = more empowered
*     Step 2: binary (4-5 = 1, 1-3 = 0)
*==============================================================================
//knowledge and awareness of rights 
** first recode the variable into same scale (higher - more knowledgeable)

label define scale  1 "Strongly disagree" 2 "Disagree" 3 "Neither" ///
                    4 "Agree" 5 "Strongly agree", replace
label define scale2 1 "Not at all sure" 2 "Not sure" 3 "Neither" ///
                    4 "Sure" 5 "Completely sure", replace
label define yesno  0 "No" 1 "Yes", replace

*--- A3.1 Knowledge / awareness of rights (s12_1 - s12_8) ----------------------
* s12_1age and s12_6quality are already in the right direction
foreach var in s12_2kenya s12_3kisumu s12_4private s12_5complain ///
               s12_7complainto s12_8answer {
    clonevar `var'_re = `var'
    recode `var'_re (1=5) (2=4) (3=3) (4=2) (5=1)
    label values `var'_re scale
}
foreach var in s12_1age s12_2kenya_re s12_3kisumu_re s12_4private_re ///
               s12_5complain_re s12_6quality s12_7complainto_re s12_8answer_re {
    clonevar b_`var' = `var'
    recode b_`var' (1/3 = 0) (4/5 = 1) (else = .)                
    label values b_`var' yesno
}

*--- A3.2 Self-efficacy for participation (s12_9 - s12_18) ---------------------
foreach var in s12_9family s12_10want s12_11hhduties s12_12express ///
               s12_13notagree s12_14most s12_15fairly s12_16consider ///
               s12_17women s12_18entitlements {
    clonevar `var'_re = `var'
    recode `var'_re (1=5) (2=4) (3=3) (4=2) (5=1)
    label values `var'_re scale2
    clonevar b_`var'_re = `var'_re
    recode b_`var'_re (1/3 = 0) (4/5 = 1) (else = .)            
    label values b_`var'_re yesno
}

*--- A3.3 Collective efficacy (s12_19 - s12_22) --------------------------------
foreach var in s12_19wellbeing s12_20treated s12_21obtain s12_22health {
    clonevar `var'_re = `var'
    recode `var'_re (1=5) (2=4) (3=3) (4=2) (5=1)
    label values `var'_re scale2
    clonevar b_`var'_re = `var'_re
    recode b_`var'_re (1/3 = 0) (4/5 = 1) (else = .)             
    label values b_`var'_re yesno
}

*--- A3.4 Social action (s12_23 - s12_25) - raw variables used ------------------

 
*==============================================================================
* A4. EMPOWERMENT DOMAIN SCORES (0-1)
*==============================================================================
* [NOTE] rowtotal(..., m) / k : a missing item counts as 0; the domain is
*        missing only if ALL its items are missing. 
egen b_economic = rowtotal(b_employment b_paid_employment), m
replace b_economic = b_economic / 2

egen b_lifecourse = rowtotal(b_agecohab b_firstsex_age18above), m
replace b_lifecourse = b_lifecourse / 2
//replace b_lifecourse = .5 if missing(b_lifecourse)

egen b_social_mobility = rowtotal(b_s12_9family_re b_s12_10want_re ///
    b_s12_11hhduties_re), m
replace b_social_mobility = b_social_mobility / 3

egen b_social_expression = rowtotal(b_s12_12express_re b_s12_13notagree_re ///
    b_s12_14most_re b_s12_15fairly_re b_s12_16consider_re), m
replace b_social_expression = b_social_expression / 5

egen b_social_collectivity = rowtotal(b_s12_19wellbeing_re b_s12_20treated_re ///
    b_s12_21obtain_re b_s12_22health_re), m
replace b_social_collectivity = b_social_collectivity / 4

egen b_social_action = rowtotal(s12_23womgrp s12_24help s12_25improve), m
replace b_social_action = b_social_action / 3

egen b_health_seeking = rowtotal(b_s12_17women_re b_s12_18entitlements_re ///
    b_religion_fp_noimpact), m
replace b_health_seeking = b_health_seeking / 3

* Health seeking without the religion item (sensitivity)
egen b_health_seeking_withoutreligion = rowtotal(b_s12_17women_re ///
    b_s12_18entitlements_re), m
replace b_health_seeking_withoutreligion = b_health_seeking_withoutreligion / 2

* Social total = equal-weight mean of 4 social subscales
* [NOTE] missing if any subscale missing. Factor analysis supports the 4
*        subscales (r = 0.15-0.53 between factors, alpha = 0.53)
gen b_social_total = (b_social_mobility + b_social_expression + ///
                      b_social_collectivity + b_social_action) / 4


/* Validation of the social score (run when needed)
local soc b_social_mobility b_social_expression b_social_collectivity b_social_action
pwcorr `soc', sig obs
alpha `soc', item
local items b_s12_9family_re b_s12_10want_re b_s12_11hhduties_re ///
    b_s12_12express_re b_s12_13notagree_re b_s12_14most_re b_s12_15fairly_re ///
    b_s12_16consider_re b_s12_19wellbeing_re b_s12_20treated_re ///
    b_s12_21obtain_re b_s12_22health_re s12_23womgrp s12_24help s12_25improve
tetrachoric `items'
matrix R = r(Rho)
factormat R, n(`r(N)') factors(4)
rotate, promax
estat common
*/
	

*--- A4.1 0-100 versions -------------------------------------------------------
gen norm_edu                    = b_secondary * 100
gen norm_economic               = b_economic * 100
gen norm_lifecourse             = b_lifecourse * 100
gen norm_social_mobility        = b_social_mobility * 100
gen norm_social_expression      = b_social_expression * 100
gen norm_social_collectivity    = b_social_collectivity * 100
gen norm_social_action          = b_social_action * 100
gen norm_health_seeking         = b_health_seeking * 100
gen norm_social_total           = b_social_total * 100
gen norm_health_seek_noreligion = b_health_seeking_withoutreligion * 100

	
*==============================================================================
* A5. COMPOSITE EMPOWERMENT INDEX
*==============================================================================
* [FIX] the old line ended with "/// MORE weights..." - a line-continuation
*       marker, not a comment. It only worked because the next line was blank.

* (a) 8 components - social gets 4/8 = 50% of the weight
gen b_empowerment = (b_secondary + b_economic + b_lifecourse + ///
                     b_social_mobility + b_social_expression + ///
                     b_social_collectivity + b_social_action + ///
                     b_health_seeking) / 8
label variable b_empowerment "Empowerment, 8 components (social = 50%)"

* (b) MAIN: 5 domains, equal weight (20% each)
gen b_empowerment_social_sum = (b_secondary + b_economic + b_lifecourse + ///
                                b_social_total + b_health_seeking) / 5
label variable b_empowerment_social_sum "Empowerment, 5 equal-weight domains"

* ROBUSTNESS: person-mean, requires at least 4 of 5 domains
egen n_dom = rownonmiss(b_secondary b_economic b_lifecourse b_social_total b_health_seeking)
egen b_empowerment_mean = rowmean(b_secondary b_economic b_lifecourse ///
                         b_social_total b_health_seeking) if n_dom >= 4
label variable b_empowerment_mean "Empowerment, mean of available domains (>=4 of 5)"

egen b_empowerment_sd = std(b_empowerment_mean)
label variable b_empowerment_sd "Empowerment (standardized, per 1 SD)"

* (c) Sensitivity: no life course (incomplete), no religion item
gen b_empowerment_alter = (b_secondary + b_economic + b_social_total + ///
                           b_health_seeking_withoutreligion) / 4
label variable b_empowerment_alter "Empowerment, sensitivity (no life course/religion)"

egen b_empowerment_alter_sd = std(b_empowerment_alter)
label variable b_empowerment_alter_sd "Alternative empowerment (standardized, per 1 SD)"


count if !missing(b_empowerment_social_sum)
count if !missing(b_empowerment_alter)


*==============================================================================
* A6. OUTCOME 0 - FP USE
*==============================================================================
clonevar current_fp  = s5_1fpusage          // current use
clonevar previous_fp = s5_4fpprevious       // not current, used before

gen byte any_fpuse = .
replace any_fpuse = 1 if current_fp == 1 | previous_fp == 1
replace any_fpuse = 0 if current_fp == 0 & previous_fp == 0
label define any_fpuse 0 "Never used FP" 1 "Currently or previously used FP", replace
label values any_fpuse any_fpuse
label variable any_fpuse "Ever used FP"

/*among contraceptive users, female vs. couple methods 
gen female_methods = inlist(MainMethod,7,8,4,5,6,3) if MainMethod<.
	label variable female_methods "(users) female-decisive methods"
*/


*==============================================================================
* A7. CURRENT FP FACILITY (name and type) - current users only
*==============================================================================
* Facility name codes: 88888 = outside Kisumu, 99999 = private (assigned here),
*                      66666 = private facility (codebook)

clonevar current_fp_name   = s5_11afpfacname_pl
clonevar ever_fp_name      = s6_0bfacname
clonevar ever_fp_type      = s6_0atype
clonevar ever_public_visit = s8_13facname

count if current_fp == 1                                  // 1315
count if current_fp == 1 & missing(current_fp_name)       // 374 to fill

*--- A7.1 Fill missing facility names -----------------------------------------
* Step 1: private source -> 99999  (99 = DK left missing)
replace current_fp_name = 99999 if missing(current_fp_name) ///
    & inlist(s5_8fpobtainlast, 6,7,8,11,12,13,14,16,17,19,21,7777,77777)
count if current_fp == 1 & missing(current_fp_name)       // 78 left

* Step 2: assume same facility as "ever used" facility
replace current_fp_name = ever_fp_name if missing(current_fp_name) & current_fp == 1
count if current_fp == 1 & missing(current_fp_name)       // 76 left

* Step 3: assume same facility as last public facility visited
replace current_fp_name = ever_public_visit if missing(current_fp_name) & current_fp == 1
count if current_fp == 1 & missing(current_fp_name)       // 20 left

* Step 4: still missing but ever-used type is private -> 99999
replace current_fp_name = 99999 if missing(current_fp_name) & missing(ever_fp_name) ///
    & current_fp == 1 & ever_fp_type == 2
//if currently using fp but missing in facility names, i assume they used same facility before (at least they know the specific types). 1 obs filled. 

*--- A7.2 Facility type --------------------------------------------------------
* [FIX] the old rule "name < 88888 = public" classified 66666 (private) - and
*       any other special code below 88888 - as public in Kisumu.
* [CHECK] list all special codes:  tab current_fp_name if current_fp_name >= 60000
gen current_fp_type = .
replace current_fp_type = 1 if current_fp == 1 & !missing(current_fp_name) ///
    & !inlist(current_fp_name, 66666, 88888, 99999)
replace current_fp_type = 2 if current_fp == 1 & inlist(current_fp_name, 66666, 99999)
replace current_fp_type = 3 if current_fp == 1 & current_fp_name == 88888
label define current_fp_type 1 "Public, in Kisumu" 2 "Any private" ///
                             3 "Outside of Kisumu", replace
label values current_fp_type current_fp_type
label variable current_fp_type "Type of facility (current users)"
tab current_fp_type, missing          // before fix: 889 public / 297 private / 110 outside
	

*==============================================================================
* A8. OUTCOME 1 - ALIGNED / MISALIGNED FP USE  (Brooks et al. 2025, BMJ PH)
*==============================================================================

*--- A8.1 FP use misalignment --------------------------------------------------
gen byte misaligned_use = .
replace misaligned_use = 0 if s5_1fpusage == 0 & s5_2fpwish == 0   // non-user, no wish
replace misaligned_use = 1 if s5_1fpusage == 0 & s5_2fpwish == 1   // non-user, wants FP
replace misaligned_use = 0 if s5_1fpusage == 1 & s5_3fpglad == 1   // user, glad
replace misaligned_use = 1 if s5_1fpusage == 1 & s5_3fpglad == 0   // user, not glad
label define misaligned_use 0 "Aligned" 1 "Misaligned", replace
label values misaligned_use misaligned_use
label variable misaligned_use "FP use misalignment"

gen byte aligned_use = 1 - misaligned_use
label define aligned_use 0 "Misaligned" 1 "Aligned", replace
label values aligned_use aligned_use
label variable aligned_use "FP use alignment"

*--- A8.2 Non-preferred method (users only) ------------------------------------
gen byte nonpreferred_fpusers = .
replace nonpreferred_fpusers = 1 if s5_1fpusage == 1 & s7_16prefer == 1
replace nonpreferred_fpusers = 0 if s5_1fpusage == 1 & s7_16prefer == 0
label define preference 0 "Using preferred method" 1 "Not using preferred method", replace
label values nonpreferred_fpusers preference
label variable nonpreferred_fpusers "(Users) not using preferred method"

*--- A8.3 Alignment x preference (users only) ----------------------------------
gen byte cat_misaligned = .
replace cat_misaligned = 1 if s5_1fpusage == 1 & s5_3fpglad == 1 & s7_16prefer == 0
replace cat_misaligned = 2 if s5_1fpusage == 1 & s5_3fpglad == 1 & s7_16prefer == 1
replace cat_misaligned = 3 if s5_1fpusage == 1 & s5_3fpglad == 0 & s7_16prefer == 0
replace cat_misaligned = 4 if s5_1fpusage == 1 & s5_3fpglad == 0 & s7_16prefer == 1
label define cat_misaligned 1 "Aligned, preferred" 2 "Aligned, non-preferred" ///
                            3 "Misaligned, preferred" 4 "Misaligned, non-preferred", replace
label values cat_misaligned cat_misaligned
label variable cat_misaligned "(Users) alignment x method preference"

gen byte b_aligned_preferred = (cat_misaligned == 1) if !missing(cat_misaligned)
label define b_aligned_preferred 0 "Other" 1 "Aligned, preferred", replace
label values b_aligned_preferred b_aligned_preferred
label variable b_aligned_preferred "(Users) aligned and using preferred method"


*==============================================================================
* A9. PERCEIVED BEST FACILITY = FACILITY ACTUALLY VISITED
*     s8_4facname1_j = facility j listed;  s8_6*_rankj = rank given to facility j
*     1 = visited the facility she ranked #1
*     0 = visited her #2/#3, or a facility she did not list
*     . = not in sample, or no facility ranked #1
*==============================================================================
capture drop fp_sample n_listed n_rank1 visited_top b_perceived_fac_best

local r1 s8_6a_rank1
local r2 s8_6b_rank2
local r3 s8_6c_rank3

* --- Sample: current users of a public facility in Kisumu ----------------------
* [CHECK] exclusion codes: 4 digits (8888/9999) or 5 (88888/99999)?
gen byte fp_sample = current_fp == 1 & current_fp_type == 1 & ///
                     !missing(current_fp_name) & ///
                     !inlist(current_fp_name, 8888, 9999)

egen n_listed = rownonmiss(s8_4facname1_1 s8_4facname1_2 s8_4facname1_3)

* --- How many listed facilities were ranked #1 (should be exactly 1) -----------
gen byte n_rank1 = 0
forvalues j = 1/3 {
    replace n_rank1 = n_rank1 + (`r`j'' == 1 & !missing(s8_4facname1_`j'))
}

* --- Did she visit a facility she ranked #1? ----------------------------------
gen byte visited_top = 0
forvalues j = 1/3 {
    replace visited_top = 1 if `r`j'' == 1 & ///
                               !missing(s8_4facname1_`j') & ///
                               current_fp_name == s8_4facname1_`j'
}

* --- Main variable: defined only if she identified a #1 facility --------------
gen byte b_perceived_fac_best = visited_top if fp_sample == 1 & n_rank1 >= 1

label define perceived_best 0 "Visited #2/#3 or unlisted facility" ///
                            1 "Visited her #1-ranked facility", replace
label values b_perceived_fac_best perceived_best
label variable b_perceived_fac_best "Last FP visit was to her #1-ranked facility"

* --- Checks --------------------------------------------------------------------
tab b_perceived_fac_best if fp_sample, missing
tab n_rank1 if fp_sample, missing            // >1 = tie at rank 1 -> inspect
tab n_listed n_rank1 if fp_sample, missing   // who has no #1 and why
list s8_4facname1_* `r1' `r2' `r3' current_fp_name if fp_sample & n_rank1 > 1
 
** make indicator for those who knew where to use, and who planned to use contraception, but ranked private facility as top 
** based on the code book, facility name 66666 is private facility
** so I'm finding observation where b_perceived_fac_best == 0 but current_fp name == 99999 and first ranking is 66666 : meaning that people
** uses private facility and rank them as first one (but this woudl not affect the result, since we are confining those who uses public facilities as a current visiting facility)

*==============================================================================
* A10. SAVE WOMEN FILE
*==============================================================================
save "$out_women", replace


********************************************************************************
********************************************************************************
**                                                                            **
**                       PART B. FACILITY AUDIT (UAV)                         **
**                                                                            **
********************************************************************************
********************************************************************************
		
use "$f_facility", clear

*--- B1. Contraceptive supply (9 methods) --------------------------------------

egen count_supply_available = rowtotal(un_s2_3a_oralpill un_s2_3b_progestin ///
    un_s2_3c_econtrac un_s2_3d_mcondom un_s2_3e_fcondom un_s2_3f_injectables ///
    un_s2_3g_implant un_s2_3h_iud un_s2_3i_sdm), m
label variable count_supply_available "Number of FP methods available (0-9)"

summarize count_supply_available, detail
gen byte supply_available_50 = (count_supply_available >= 5) if !missing(count_supply_available)
label variable supply_available_50 "5+ of 9 methods available"

* [FIX] missing count was coded 1 ("." >= p75 is true in Stata).
*       Facilities 20503 and 22064 (no audit) had supply_available_75 = 1.
summarize count_supply_available, detail
gen byte supply_available_75 = (count_supply_available >= r(p75)) ///
    if !missing(count_supply_available)
label variable supply_available_75 "Methods available at/above 75th percentile"

*--- B2. Basic amenities: electricity + water + duty roster --------------------
egen basic_facility = rowtotal(un_s2_3j_elec un_s2_3k_water un_s2_3l_roster), m
recode basic_facility (1/2 = 0) (3 = 1)
label variable basic_facility "Has electricity, water and duty roster (all 3)"

*--- B3. Mean imputation ------------------------------------------------------
* [NOTE] 2 facilities with no audit get the mean number of methods available
*        across the other facilities
// replace count_supply_available = `mean_supply' if supply_imputed == 1
// label variable count_supply_available "Number of FP methods available (0-9; 2 imputed with mean)"

*--- B3. Facility level --------------------------------------------------------
gen fa_level_pl = .
replace fa_level_pl = 0 if inlist(facility_type, 2, 3)
replace fa_level_pl = 1 if facility_type > 3 & !missing(facility_type)
label define fa_level_pl 0 "Primary" 1 "Secondary", replace
label values fa_level_pl fa_level_pl
label variable fa_level_pl "Primary vs secondary facility"

clonevar fa_type_pl = facility_type

*--- B4. Key + keep + save -----------------------------------------------------
clonevar current_fp_name = facility_id              // merge key

keep current_fp_name fa_level_pl fa_type_pl subcounty urban_rural ///
     un_s1_5time un_s2_1scharter un_s2_2charterclear ///
     un_s2_3a_oralpill un_s2_3b_progestin un_s2_3c_econtrac un_s2_3d_mcondom ///
     un_s2_3e_fcondom un_s2_3f_injectables un_s2_3g_implant un_s2_3h_iud ///
     un_s2_3i_sdm un_s2_3j_elec un_s2_3k_water un_s2_3l_roster ///
     NumberOfProviders count_supply_available supply_available_50 ///
     supply_available_75 basic_facility

isid current_fp_name
save "$out_fac", replace			 
								 
								 
********************************************************************************
********************************************************************************
**                                                                            **
**                PART C. MYSTERY CLIENT -> FACILITY QUALITY INDEX            **
**                                                                            **
********************************************************************************
********************************************************************************

use "$f_mc", clear                     // 411 visits, 137 facilities

*==============================================================================
* C1. SAMPLE AND MERGE WITH FACILITY AUDIT
*==============================================================================
drop if s1_2provabsent == 1            // 10 visits: all providers were absent and/or the facility was closed for the entire day -> 401

clonevar current_fp_name  = facility_id
clonevar facility_type_mc = facility_type
gen byte facility_type_secondary = inlist(facility_type_mc, 4, 5) ///
    if !missing(facility_type_mc)

merge m:1 current_fp_name using "$out_fac"
tab _merge                             // expect 3 = 401, 2 = 1 (closed facility)
keep if _merge == 3
drop _merge
 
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
 
*==============================================================================
* C2. CLINICAL / METHOD PROVISION ITEMS
*==============================================================================
clonevar b_opening_ontime        = s1_1open           // open by 8 am
clonevar b_measure_weight        = s1_8weight
clonevar b_measure_bp            = s1_9bloodp
clonevar b_ask_history           = s1_10history
clonevar b_ask_prefer_methods    = s1_13preffmethod
clonevar b_assign_prefer_methods = s1_14assmethod     // offered preferred method

gen byte b_assign_any_methods = (s1_14assmethod == 1 | s1_16method == 1) ///
    if !missing(s1_14assmethod) | !missing(s1_16method)
label define assign_any_methods_lb 0 "No" 1 "Yes (preferred or any method)", replace
label values b_assign_any_methods assign_any_methods_lb
label variable b_assign_any_methods "Offered any contraceptive method"

*--- C2.1 Number of modern methods mentioned (S1Q12) ---------------------------
* Modern = 1-5, 8-11; traditional = 6 (natural), 7 (LAM); 77 checked by text
egen n_modern = rowtotal(s1_12memethod_1 s1_12memethod_2 s1_12memethod_3 ///
    s1_12memethod_4 s1_12memethod_5 s1_12memethod_8 s1_12memethod_9 ///
    s1_12memethod_10 s1_12memethod_11), missing
replace n_modern = n_modern + 1 if s1_12memethod_77 == 1 & ///
    regexm(lower(s1_12memethod_oth), "patch|ring")
label variable n_modern "Number of modern methods mentioned"

gen byte modern_multiple_suggest = (n_modern >= 2) if !missing(n_modern)
label define modern_multiple_suggest 0 "0 or 1 modern method mentioned" ///
                                     1 "2+ modern methods mentioned", replace
label values modern_multiple_suggest modern_multiple_suggest
label variable modern_multiple_suggest "Provider mentioned more than one modern method"

gen byte no_method_mentioned = (s1_12memethod_88 == 1) if !missing(s1_12memethod_88)
label define no_method_mentioned 0 "At least one method mentioned" ///
                                 1 "No method mentioned", replace
label values no_method_mentioned no_method_mentioned
label variable no_method_mentioned "Provider mentioned no method"

* [FIX] expected counts updated - closed visits are already dropped (no ".")
tab n_modern, missing                  // 0 = 120, 1 = 37, 2+ = 244
tab modern_multiple_suggest, missing   // 0 = 157, 1 = 244
tab no_method_mentioned, missing       // 0 = 281, 1 = 120

*==============================================================================
* C3. INFORMED CHOICE COUNSELING (MII) - 3 items
*==============================================================================
capture drop b_sideeffect b_switch b_handleside

*--------------------------------------------------------------
* 1. Told about side effects (S2Q1)
*    Asked only if a method was offered -> missing if not offered
*--------------------------------------------------------------
clonevar b_sideeffect = s2_1sideeffects
replace b_sideeffect = 0 if missing(b_sideeffect) & s1_2provabsent == 0

label define b_sideeffect 0 "Not told about side effects" ///
                          1 "Told about side effects", replace
label values b_sideeffect b_sideeffect
label variable b_sideeffect "Provider told MC what side effects to expect (missing = 0)"

tab b_sideeffect, missing     // expect 1 = 113, 0 = 288, . = 0

*--------------------------------------------------------------
* 2. Told about switching methods (S2Q4)
*    Same skip pattern as S2Q1 -> missing if not offered
*--------------------------------------------------------------
clonevar b_switch = s2_4switching
replace b_switch = 0 if missing(b_switch) & s1_2provabsent == 0

label define b_switch 0 "Not told about switching" ///
                      1 "Told about switching", replace
label values b_switch b_switch
label variable b_switch "Provider told MC she could switch if method does not work well (missing = 0)"

tab b_switch, missing     // expect 1 = 98, 0 = 303, . = 0
*--------------------------------------------------------------
* 3. Told how to handle side effects (S2Q3)
*    Asked only if told about side effects -> missing otherwise
*    (3 MCs answered S2Q3 despite S2Q1 = No; their answers are kept)
*--------------------------------------------------------------
clonevar b_handleside = s2_3handleside
replace b_handleside = 0 if missing(b_handleside) & s1_2provabsent == 0

label define b_handleside 0 "Not told how to handle side effects" ///
                          1 "Told how to handle side effects", replace
label values b_handleside b_handleside
label variable b_handleside "Provider suggested ways to handle side effects (missing = 0)"

tab b_handleside, missing     
*--------------------------------------------------------------
* Checks
*--------------------------------------------------------------
tab b_sideeffect, missing         
tab b_switch,     missing        
tab b_handleside, missing         
	
** s2_3handleside - having a weird skip patterns - maybe only asked to answer among those who answer having explained s2_1sideffect = yes? 

*==============================================================================
* C4. RESPECTFUL CARE - 6 items
*==============================================================================
clonevar b_greet_respect = s3_1greet
clonevar b_repgoals      = s3_2repgoals
clonevar b_question      = s3_3question
clonevar b_provquest     = s3_4provquest

* No disrespect (includes "other", _77)
gen byte b_noneof_disrespect = .
replace b_noneof_disrespect = 1 if s3_5prov_99 == 1
replace b_noneof_disrespect = 0 if s3_5prov_1 == 1 | s3_5prov_2 == 1 | s3_5prov_3 == 1 | ///
    s3_5prov_4 == 1 | s3_5prov_5 == 1 | s3_5prov_6 == 1 | s3_5prov_77 == 1
label define b_noneof_disrespect 1 "No disrespectful behavior" ///
    0 "Shouted/scolded/threatened/insulted/laughed/ignored/other", replace
label values b_noneof_disrespect b_noneof_disrespect
label variable b_noneof_disrespect "Provider did not act disrespectfully"
				 
gen b_secure_privacy = . 
 	replace b_secure_privacy = 1 if s3_7privacy_99 == 1 
	replace b_secure_privacy = 0 if s3_7privacy_1 == 1 | s3_7privacy_2 == 1 | s3_7privacy_3 == 1 | s3_7privacy_4 == 1 | s3_7privacy_77 == 1  
		label define b_secure_privacy 1 "not experienced any violation of privacy" 0 "experienced violation of privacy" 
		label values b_secure_privacy b_secure_privacy
		label variable b_secure_privacy "provider did not violate the privacy"

*==============================================================================
* C5. TRANSPARENCY, PAYMENT AND TIME - 4 items
*==============================================================================
//informal payment - 2 items 
capture drop b_publicprice b_no_informal_payment
gen byte b_publicprice = (s4_1price == 1) if !missing(s4_1price)
label define b_publicprice 1 "Price posted publicly" 0 "Price not posted", replace
label values b_publicprice b_publicprice
label variable b_publicprice "Official FP prices posted publicly"

gen byte b_no_informal_payment = (s4_4howmuch == 0) if !missing(s4_4howmuch)
replace b_no_informal_payment = 1 if s4_3discussprice == 0   // price never discussed = no payment asked
label define b_no_informal_payment 1 "Not asked to pay" 0 "Asked to pay", replace
label values b_no_informal_payment b_no_informal_payment
label variable b_no_informal_payment "Provider did not ask for any payment for method/services"
				 	
* Counseling time at/above 75th percentile (1 = longer = better)
capture drop tot_counselingtime_75pct
summarize dmMCSession, detail
local p75c = r(p75)
gen byte tot_counselingtime_75pct = (dmMCSession >= `p75c') if !missing(dmMCSession)
label define tot_counselingtime_75pct 1 ">= `p75c' minutes" 0 "< `p75c' minutes", replace
label values tot_counselingtime_75pct tot_counselingtime_75pct
label variable tot_counselingtime_75pct "Counseling session at or above 75th percentile"

* Wait time below 75th percentile (1 = shorter = better)
capture drop tot_wait_75pct
summarize dmWaitToSeeFP, detail
local p75w = r(p75)
gen byte tot_wait_75pct = (dmWaitToSeeFP < `p75w') if !missing(dmWaitToSeeFP)
label define tot_wait_75pct 1 "< `p75w' min" 0 ">= `p75w' min", replace
label values tot_wait_75pct tot_wait_75pct
label variable tot_wait_75pct "Wait time below 75th percentile (shorter wait)"

*==============================================================
* Checks
*==============================================================
tab1 b_greet_respect b_repgoals b_question b_provquest ///
     b_noneof_disrespect b_secure_privacy b_publicprice b_no_informal_payment ///
     tot_counselingtime_75pct tot_wait_75pct, missing

*==============================================================================
* C6. QUALITY-OF-CARE INDEX: VISIT -> FACILITY (0-1)
*==============================================================================

*--- C6.1 Facility-level opening on time ---------------------------------------
* [FIX] new variable instead of overwriting b_opening_ontime
* [NOTE] facility = 1 only if ALL MC visits found it open by 8 am
bysort current_fp_name: egen b_opening_ontime_fac = min(b_opening_ontime)
label variable b_opening_ontime_fac "Facility open by 8 am on all MC visits"

*--- C6.2 Item lists by domain -------------------------------------------------
local ready  b_opening_ontime_fac un_s2_3a_oralpill un_s2_3b_progestin ///
             un_s2_3c_econtrac un_s2_3d_mcondom un_s2_3e_fcondom ///
             un_s2_3f_injectables un_s2_3g_implant un_s2_3h_iud un_s2_3i_sdm ///
             un_s2_3j_elec un_s2_3k_water un_s2_3l_roster
local fp     modern_multiple_suggest b_measure_weight b_measure_bp b_ask_history ///
             b_ask_prefer_methods b_assign_prefer_methods
local mmi    b_sideeffect b_switch b_handleside
local resp   b_greet_respect b_repgoals b_question b_provquest ///
             b_secure_privacy b_noneof_disrespect
local transp b_publicprice b_no_informal_payment tot_counselingtime_75pct tot_wait_75pct

*--- C6.3 Checks: every item exists and is 0/1 ---------------------------------
* all items exist and are binary (1 = better quality)
foreach v in `ready' `fp' `mmi' `resp' `transp' {
    capture confirm variable `v'
    if _rc {
        di as error "`v' not found"
        continue
    }
    capture assert inlist(`v', 0, 1) | missing(`v')
    if _rc di as error "`v' is not 0/1"
}

*--- C6.4 Visits per facility --------------------------------------------------
bysort current_fp_name: gen n_mc = _N
bysort current_fp_name: gen byte fac_tag = _n == 1
tab n_mc if fac_tag
count if fac_tag                   // 136 (1 facility excluded bc it was closed all time)

*--- C6.5 Readiness items should be constant within facility ------------------- 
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

*--- C6.6 Visit-level domain scores (share of items met) -----------------------
* [FIX] "if n_ready > 0" was always true: opening time comes from the MC data,
*       so the 2 no-audit facilities still had 1 item and got readiness = 0.
*       Now readiness needs at dleast 7 of 13 items.
 
* ---- 1. provider-level domain scores (share of items met) ----
* how many audit readiness items each visit has
egen n_ready = rownonmiss(`ready')
egen q_ready  = rowmean(`ready') if n_ready > 7 //two fac without readiness score would have missingness and will be examined for quality using other domains. 
egen q_fp     = rowmean(`fp')
egen q_mmi    = rowmean(`mmi')
egen q_resp   = rowmean(`resp')
egen q_transp = rowmean(`transp')

*--- C6.7 Collapse to facility -------------------------------------------------
collapse (mean) q_ready q_fp q_mmi q_resp q_transp ///
         (first) n_mc, by(current_fp_name)
isid current_fp_name
count                              // 136

*--- C6.8 Composite: equal-weight mean of 5 domains ----------------------------
local domains q_ready q_fp q_mmi q_resp q_transp
egen n_domains = rownonmiss(`domains')
egen quality = rowmean(`domains') if n_domains >= 4
label variable quality "Facility quality: mean of available domains (>=4 of 5)"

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

*--- C6.9 Top-quartile facilities ----------------------------------------------
summarize quality, detail
gen byte quality_top25 = (quality >= r(p75)) if !missing(quality)
label variable quality_top25 "Facility in top quartile of quality"
tab quality_top25                      

*--- C6.10 Save ----------------------------------------------------------------
save "$out_quality", replace

********************************************************************************
********************************************************************************
**                                                                            **
**               PART D. MERGE FACILITY QUALITY ONTO WOMEN                    **
**                                                                            **
********************************************************************************
********************************************************************************
* Master = 136 facilities, using = women. Women match only if current_fp_name
* is a public Kisumu facility in the MC data.	

merge 1:m current_fp_name using "$out_women"
tab _merge
*   previous run: master only 9 (facilities no woman uses), using only 1,595,
*   matched 889  
drop _merge

  
/*==============================================================================
  Person-Centered Family Planning (PCFP) index - Kenya
  Based on: Sudhinaraset M, Afulani PA, Diamond-Smith N, Golub G, Srivastava A.
            "Development of a Person-Centered Family Planning Scale in India and
            Kenya." Studies in Family Planning 2018;49(3):237-258.
            doi:10.1111/sifp.12069

  Kenya scale = 20 items, 2 subscales:
    A. Autonomy, respectful care & communication (14 items) - in the analysis, dropped 1 item due to incomplete survey 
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

* Companion (descriptive only, not in index)
gen byte q_companion = .
replace  q_companion = 1 if s6_15companion == `YES'
replace  q_companion = 0 if s6_15companion == `NO'
label values q_companion yn01

* Labels
label variable q_timespent "PCFP - Short wait"
label variable q_intro     "PCFP - Provider introduced self"
label variable q_byname    "PCFP - Called by name"
label variable q_respect   "PCFP - Treated with respect"
label variable q_friendly  "PCFP - Provider friendly"
label variable q_care      "PCFP - Provider showed care"
label variable q_decision  "PCFP - Involved in decision"
label variable q_language  "PCFP - Understood language"
label variable q_questions "PCFP - Could ask questions"
label variable q_feeling   "PCFP - Asked how feeling"
label variable q_attention "PCFP - Full attention"
label variable q_bestcare  "PCFP - Received best care"
label variable q_trust     "PCFP - Trusted provider"
label variable q_companion "PCFP - Companion allowed"
label variable q_confiden  "PCFP - Confidentiality kept"
label variable q_enough    "PCFP - Enough staff"
label variable q_hygiene   "PCFP - Clean facility"
label variable q_water     "PCFP - Water available"
label variable q_elec      "PCFP - Electricity available"
label variable q_safety    "PCFP - Felt safe"


*==============================================================================
* E2. PCFP SCORES (companion excluded -> 19 items)
* Sudhinaraset et al. 2018, Table 3
*==============================================================================
 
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
             b_autonomy_score b_climate_score b_total_score b_total_score_equalwgt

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
label variable q_autonomy_score "PCFP autonomy & respect (0-13)"
label variable q_climate_score  "PCFP facility climate (0-6)"
label variable q_total_score    "PCFP total (0-19)"

* Proportion scores (0-1)
gen b_autonomy_score = q_autonomy_mean if !missing(q_autonomy_score)
gen b_climate_score  = q_climate_mean  if !missing(q_climate_score)
gen b_total_score    = q_total_mean    if !missing(q_total_score)
label variable b_autonomy_score "PCFP autonomy & respect (0-1)"
label variable b_climate_score  "PCFP facility climate (0-1)"
label variable b_total_score    "PCFP total (0-1)"

* Equal-weight index (each subscale counts 50%)
egen b_total_score_equalwgt = rowmean(b_autonomy_score b_climate_score)
replace b_total_score_equalwgt = . if missing(b_autonomy_score, b_climate_score)
label variable b_total_score_equalwgt "PCFP total, equal subscale weights (0-1)"

summarize q_*_score b_autonomy_score b_climate_score b_total_score b_total_score_equalwgt

*==============================================================================
* F. SAVE FINAL ANALYSIS FILE
*==============================================================================
save "$out_final", replace


/*==============================================================================
  END
==============================================================================*/

 