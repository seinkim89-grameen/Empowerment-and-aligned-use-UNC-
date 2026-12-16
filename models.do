/*==============================================================================
  PROJECT : SAFI-FP baseline - women's empowerment, FP quality of care, FP use
  FILE    : empowerment_analysis_revised.do
  PURPOSE : Estimate associations between women's empowerment and
            (1) aligned contraceptive use (primary), and (2) quality of care (secondary)
              PART 0. Setup             -> paths, packages, data, globals, programs
              PART A. Main models       -> current use and aligned use ~ empowerment (Table 2)
              PART B. Effect modification -> empowerment x current use (exploratory)
              PART C. Dimensions        -> 5 empowerment dimensions in one model (Figure 1)
              PART D. Quality of care   -> MC quality (fractional logit) and perceived quality
              PART E. Descriptives      -> Table 1, item tables, supplementary figures
              PART F. Sensitivity       -> quartiles, alternative quality, alternative
                                           empowerment index, 8 sub-dimensions

  DATA    : empowerment_analysis.dta (one row per woman, N = 2,167; facility-level
            mystery-client quality merged on by facility_id; 137 facility catchments)

  MARKERS used in this file
    [NOTE]  = analytic decision, kept as is, documented for the methods section
    [FIX]   = corrected relative to the previous version of this file
    [CHECK] = look at the output by eye once before reporting
    [EDIT]  = you must edit this line (path or variable name) before running

  Run the whole file top to bottom (locals disappear between partial runs).
==============================================================================*/


/*------------------------------------------------------------------------------
  PART 0. SETUP
------------------------------------------------------------------------------*/ 
version 16       
clear all
set more off
set seed 53943394

*--- 0.1 Paths ----------------------------------------------------------------
global root  "M:\개인자료\analysis_UNC"
global data  "$root\data"

global dout "M:\개인자료\output"
global draw "M:\개인자료\data_for_R"
capture mkdir "$dout"
capture mkdir "$draw"

/*user-written commands 
ssc install estout
ssc install table1
*/

*--- 0.4 Load data ------------------------------------------------------------
use  "$root\empowerment_analysis.dta", clear
 
*--- 0.4b Sub-county from facility data ------------------------------------
* [NOTE] Women's file has no sub-county; each facility belongs to one sub-county,
*        so sub-county is assigned from the woman's catchment facility.
preserve
use "M:\개인자료\analysis_UNC\data\safi-fp_baseline_uav-facility_public.dta", clear          // [EDIT] facility / MC file
keep facility_id subcounty facility_type
duplicates drop
isid facility_id                                    // stops if a facility has 2 sub-counties
tempfile fac_sc
save `fac_sc'
restore

merge m:1 facility_id using `fac_sc', keep(master match)
br if _merge == 1
keep if _merge == 3

*--- 0.5 Variable lists -------------------------------------------------------
* [NOTE] Main exposure = b_empowerment_social_sum: 5 equally weighted dimensions
*        (education, employment, lifecourse, social, health). Do NOT use b_empowerment
*        (8 parts; gives the social sub-dimensions 4/8 of the weight).

global expo      b_empowerment_social_sum
global expo_alter b_empowerment_alter
global expo_mean b_empowerment_mean
global all_dims5 b_secondary b_economic b_lifecourse b_social_total b_health_seeking
global all_dims  b_secondary b_economic b_lifecourse b_social_mobility b_social_expression ///
                 b_social_collectivity b_social_action b_health_seeking

* [NOTE] Covariates: number of LIVING children (not live births - fix Methods wording),
*        wealth quintile, age, marital status, sub-county; + proximity in quality models.
global controls_model1 LivingChildren_re i.wealth_quintile c.age i.CurrentlyMarried i.subcounty
global controls_model2 $controls_model1 i.distance_close

* Quality sample = current users whose source was a PUBLIC facility
*        (mystery-client data exist only for public facilities). State this in Methods.
global qsample "current_fp == 1 & current_fp_type == 1"

global bsopts "reps(500) cluster(facility_id)"   // [NOTE] cluster bootstrap, 500 reps

*--- 0.7 Program: bootstrapped AME from fractional logit -----------------------
* [FIX] the previous version had the -if- inside the program, so bootstrap resampled
*       clusters from the whole dataset; and dydx(*) requested AMEs for every dummy.
*       Now: the sample is fixed before bootstrapping (see D.1, F.2); AME for exposure only.
capture program drop ame_frac
program define ame_frac, eclass
    args outcome expo
    fracreg logit `outcome' `expo' $controls_model2
    margins, dydx(`expo') post
end

*--- 0.8 Program: odds-ratio plot for empowerment dimensions -------------------
* [FIX] the previous programs ignored model() and read whatever r(table) was left by the
*       last command. Now the stored model is restored and OR / 95% CI / p are computed
*       from its e(b) and bootstrap e(V) (normal-based, as -bootstrap- displays).
* [FIX] two near-identical programs merged; label "Economic" -> "Employment".
capture program drop make_or_plot
program define make_or_plot
    syntax, MODEL(name) VARS(string) TITLE(string) SAVE(string) COLOR(string) [MLABSIZE(string)]
    if "`mlabsize'" == "" local mlabsize "*0.8"

    quietly estimates restore `model'
    local z = invnormal(0.975)

    preserve
    tempfile plotdata
    tempname H
    postfile `H' str40 varname str80 varlbl double y double or double lb double ub double p str40 label ///
        using `plotdata', replace

    local nv : word count `vars'
    local y = `nv'
    local ylabels

    foreach v of local vars {
        local b    = _b[`v']
        local se   = _se[`v']
        local or_v = exp(`b')
        local lb_v = exp(`b' - `z'*`se')
        local ub_v = exp(`b' + `z'*`se')
        local pval = 2*normal(-abs(`b'/`se'))

        local or_fmt : display %4.2f `or_v'
        local lb_fmt : display %4.2f `lb_v'
        local ub_fmt : display %4.2f `ub_v'

             if `pval' < 0.01  local star "***"
        else if `pval' < 0.05  local star "**"
        else if `pval' < 0.10  local star "*"
        else                   local star ""
        local txt = "`or_fmt' [`lb_fmt', `ub_fmt']`star'"

        local orig_lbl "`v'"
        if "`v'" == "b_secondary"            local orig_lbl "Secondary education"
        if "`v'" == "b_economic"             local orig_lbl "Employment"
        if "`v'" == "b_lifecourse"           local orig_lbl "Lifecourse"
        if "`v'" == "b_health_seeking"       local orig_lbl "Health seeking"
        if "`v'" == "b_social_mobility"      local orig_lbl "Social mobility"
        if "`v'" == "b_social_expression"    local orig_lbl "Social expression"
        if "`v'" == "b_social_collectivity"  local orig_lbl "Social collectivity"
        if "`v'" == "b_social_action"        local orig_lbl "Social action"
        if "`v'" == "b_social_total"         local orig_lbl `""Social (mobility/expression/" "collectivity/action)""'
        local ylabels `"`ylabels' `y' `"`orig_lbl'"'"'

        post `H' ("`v'") (`"`orig_lbl'"') (`y') (`or_v') (`lb_v') (`ub_v') (`pval') (`"`txt'"')
        local y = `y' - 1
    }
    postclose `H'
    use `plotdata', clear

    twoway ///
        (rcap lb ub y, horizontal lcolor(`color') lwidth(medthin)) ///
        (scatter y or, msymbol(circle) mcolor(`color')) ///
        (scatter y or, msymbol(none) mlabel(label) mlabposition(6) mlabgap(1.5) ///
            mlabsize(`mlabsize') mlabcolor(black)), ///
        xline(1, lcolor(gs10) lpattern(dash) lwidth(thin)) ///
        xscale(range(-1 6)) xlabel(0 1 2 3 4 5 6, format(%4.1f) labsize(vsmall)) ///
        ylabel(`ylabels', labsize(vsmall) angle(0)) yscale(range(0.5 `=`nv'+0.5')) ///
        ytitle("") xtitle("") legend(off) scheme(s1mono) ///
        graphregion(fcolor(white) lcolor(white) margin(l=25)) ///
        plotregion(fcolor(white) lcolor(white) style(none) margin(zero)) ///
        xsize(6.5) ysize(4) title(`"`title'"', size(small) position(11)) ///
        saving(`"`save'"', replace)
    restore
end


/*------------------------------------------------------------------------------
  PART A. MAIN MODELS: current use and aligned use ~ empowerment   (Table 2)
------------------------------------------------------------------------------*/

*--- A.1 Current contraceptive use, all women -----------------------------------
* [NOTE] Reported in Table 2 - add this model to the Methods.
bootstrap, $bsopts: logit current_fp $expo_mean $controls_model1 if current_fp < ., or
estimates store current_use

*--- A.2 Aligned use, all women (PRIMARY MODEL) ---------------------------------
bootstrap, $bsopts: logit aligned_use $expo_mean $controls_model1 if current_fp < ., or
estimates store full_sumsocial

* analytic-sample flag used by every descriptive table and figure
* [FIX] Table 1, quartiles and item summaries previously each used a different sample.
capture drop s_main
gen byte s_main = e(sample)
label variable s_main "Analytic sample, aligned-use model"
di "Primary model: N = " e(N) ", clusters = " e(N_clust) ", failed reps = " e(N_misreps)

*--- A.3 Aligned use, current users ---------------------------------------------
bootstrap, $bsopts: logit aligned_use $expo_mean $controls_model1 if current_fp == 1, or
estimates store users_sumsocial
di "Users: failed reps = " e(N_misreps)          // [CHECK] perfect prediction in some reps?

*--- A.4 Aligned use, non-users -------------------------------------------------
bootstrap, $bsopts: logit aligned_use $expo_mean $controls_model1 if current_fp == 0, or
estimates store nonusers_sumsocial
di "Non-users: failed reps = " e(N_misreps)      // [CHECK]

*--- A.5 Table 2 ----------------------------------------------------------------
* [FIX] column titles: "All" was the current-use model.
esttab current_use full_sumsocial users_sumsocial nonusers_sumsocial ///
    using "$dout/table2_aligned_results.rtf", replace ///
    eform onecell ///
    mtitle("Current use" "Aligned: all" "Aligned: users" "Aligned: non-users") ///
    cells("b(fmt(2) star) ci(fmt(2))") ///
    star(* 0.10 ** 0.05 *** 0.01) ///
    note("Odds ratios. Bootstrapped SEs (500 reps) clustered at facility level")

/*------------------------------------------------------------------------------
  PART B. EFFECT MODIFICATION BY CURRENT USE   (exploratory)
  [NOTE] Not in Methods: add it as a test of effect modification, or move to supplement.
------------------------------------------------------------------------------*/
*--- B.1 Pooled model with interaction ------------------------------------------
bootstrap, $bsopts: logit aligned_use c.$expo_mean##i.current_fp $controls_model1 if current_fp < ., or
estimates store full_sumsocial_interact

*--- B.2 Predicted probabilities by use status ----------------------------------
summarize $expo_mean if s_main                       // [CHECK] range for the at() grid

* [FIX] -margins r.current_fp- gave ONE contrast line, but the legend labelled two lines.
capture label define cfp_lbl 0 "Not currently using FP" 1 "Currently using FP"
label values current_fp cfp_lbl                 // marginsplot builds the legend from these
margins current_fp, at($expo_mean = (0(.01)1))
marginsplot, ///
    title("Predicted probability of aligned use") ///
    xtitle("Empowerment score (0-1)") ytitle("Pr(aligned use)")
graph export "$dout/figS_interaction_margins.png", replace width(3000)

*--- B.3 Slopes ------------------------------------------------------------------
* [FIX] these two are NOT equivalent (the old comment said so):
margins, dydx($expo_mean) at(current_fp = (0 1))                  // probability scale
lincom $expo_mean + 1.current_fp#c.$expo_mean, or                      // odds ratio among users

/*------------------------------------------------------------------------------
  PART C. EMPOWERMENT DIMENSIONS IN ONE MODEL   (Figure 1)
  [NOTE] Composite replaced by its 5 dimensions, same covariates as Part A.
------------------------------------------------------------------------------*/

*--- C.1 Models -----------------------------------------------------------------
set seed 12345
bootstrap, $bsopts nodots: logit current_fp  $all_dims5 $controls_model1 if current_fp < ., or
estimates store dec5_curfp

set seed 12345
bootstrap, $bsopts nodots: logit aligned_use $all_dims5 $controls_model1 if current_fp < ., or
estimates store dec5_al_full

set seed 12345
bootstrap, $bsopts nodots: logit aligned_use $all_dims5 $controls_model1 if current_fp == 1, or
estimates store dec5_al_user

set seed 12345
bootstrap, $bsopts nodots: logit aligned_use $all_dims5 $controls_model1 if current_fp == 0, or
estimates store dec5_al_nonuser

*--- C.2 Panels -----------------------------------------------------------------
make_or_plot, model(dec5_curfp)      vars($all_dims5) color(ebblue)  ///
    title("(A) Current FP use — all women")      save("$dout/g1_curfpMain.gph")
make_or_plot, model(dec5_al_full)    vars($all_dims5) color(maroon)  ///
    title("(B) Aligned use — all women")         save("$dout/g2_aligned_fullMain.gph")
make_or_plot, model(dec5_al_user)    vars($all_dims5) color(orange)  ///
    title("(C) Aligned use — current FP users")  save("$dout/g3_aligned_userMain.gph")
make_or_plot, model(dec5_al_nonuser) vars($all_dims5) color(emerald) ///
    title("(D) Aligned use — non-users")         save("$dout/g4_aligned_nonuserMain.gph")

*--- C.3 Figure 1 ---------------------------------------------------------------
graph combine ///
    "$dout/g1_curfpMain.gph" "$dout/g2_aligned_fullMain.gph" ///
    "$dout/g3_aligned_userMain.gph" "$dout/g4_aligned_nonuserMain.gph", ///
    rows(2) cols(2) graphregion(fcolor(white) lcolor(white)) ///
    imargin(tiny) xsize(10) ysize(8) scale(0.95)
graph save   "$dout/fig1_decomp_4models.gph", replace
graph export "$dout/fig1_decomp_4models.png", replace width(3000)

/*------------------------------------------------------------------------------
  PART D. QUALITY OF CARE ~ EMPOWERMENT
------------------------------------------------------------------------------*/

*--- D.1 Fix the MC-quality analytic sample -------------------------------------
quietly fracreg logit quality $expo_mean $controls_model2 if $qsample
capture drop s_q
gen byte s_q = e(sample)
label variable s_q "Analytic sample, MC quality model"
assert inrange(quality, 0, 1) if s_q          // fractional logit needs 0 <= y <= 1

*--- D.2 Fractional logit, bootstrapped AME (Table 3) ---------------------------
* [NOTE] Results reported as average marginal effects - state this in Methods.
preserve
keep if s_q
bootstrap, $bsopts: ame_frac quality $expo_mean
estimates store quality_ame
local nclust_q = e(N_clust)

* same model on the odds-ratio scale (optional, for comparison)
bootstrap, $bsopts: fracreg logit quality $expo_mean $controls_model2
estimates store quality_or
restore

esttab quality_ame using "$dout/table3_quality_ame_frac.rtf", replace ///
    cells("b(fmt(3) star) ci(fmt(3))") star(* 0.10 ** 0.05 *** 0.01) label ///
    title("Fractional logit: average marginal effect of empowerment on MC quality score") ///
    note("AME = change in quality score (0-1) per 1-unit change in empowerment (0-1). Bootstrapped CIs, 500 reps, `nclust_q' facility clusters.")
 
*--- D.3 Perceived quality: visit to best-ranked facility -----------------------
* [FIX] described in Methods but had no code.
* [NOTE] sample = plans to use FP in next 12 months AND knows where to go; public only.
local perc_outcome b_perceived_fac_best     // 1 = last visit to her #1-ranked facility
 
    bootstrap, $bsopts: logit `perc_outcome' $expo_mean $controls_model2 if s_q, or
    estimates store perceived_q
    esttab perceived_q using "$dout/table3b_perceived_quality.rtf", replace eform ///
        cells("b(fmt(2) star) ci(fmt(2))") star(* 0.10 ** 0.05 *** 0.01) ///
 
*--- 1. Who are the 10, and which facilities? -------------------------------
list unique_id facility_id subcounty current_fp_type ///
     if $qsample & missing(quality), sepby(facility_id) noobs

tab facility_id if $qsample & missing(quality), missing

/*------------------------------------------------------------------------------
  PART E. DESCRIPTIVES
------------------------------------------------------------------------------*/

* TABLE 1 (Descriptive)* 

*--- E.1 Table 1 ----------------------------------------------------------------
* [FIX] sample s_main (was aligned_use<.); exposure $expo (was b_empowerment).
* [CHECK] qual_prov_mean vs b_quality: keep only the quality variable used in Part D;
*         quality is defined only in s_q, so consider reporting it in a separate block.
table1 if s_main, ///
    vars(LivingChildren_re contn %2.1f \ wealth_quintile cat %2.1f \ age_cat cat \ ///
         CurrentlyMarried cat \ b_secondary bin \ b_employment bin \ b_paid_employment bin \ ///
         b_firstsex_age18above bin \ b_agecohab bin \ any_fpuse bin \ current_fp bin \ ///
         distance_close bin \ aligned_use bin \ b_empowerment_social_sum contn %2.1f \ ///
         b_quality contn %2.1f \ current_fp_type cat \ subcounty_id cat) ///
    pdp(1) saving("$dout/table1.xlsx", replace)
		

*--- E.2 Table S1: empowerment items --------------------------------------------
* [FIX] sample s_main (was current_fp<.).
* [NOTE] Methods say "Table 1 presented the full list of empowerment indicators" - this
*        list is a supplementary table; fix the reference.
preserve
gen varname = ""
foreach s in n mean sd min max {
    gen `s' = .
}
local vars b_secondary b_firstsex_age18above b_agecohab b_employment b_paid_employment ///
    s12_23womgrp_re s12_24help_re s12_25improve_re                                 /// social participation
    b_s12_9family_re b_s12_10want_re b_s12_11hhduties_re                           /// mobility
    b_s12_12express_re b_s12_13notagree_re b_s12_14most_re b_s12_15fairly_re b_s12_16consider_re /// expression
    b_s12_19wellbeing_re b_s12_20treated_re b_s12_21obtain_re b_s12_22health_re    /// collective efficacy
    b_s12_17women_re b_s12_18entitlements_re b_religion_fp_noimpact                // health seeking
local i = 1
foreach v of local vars {
    quietly summarize `v' if s_main
    replace varname = "`v'" in `i'
    replace n    = r(N)    in `i'
    replace mean = r(mean) in `i'
    replace sd   = r(sd)   in `i'
    replace min  = r(min)  in `i'
    replace max  = r(max)  in `i'
    local ++i
}
keep if varname != ""
keep varname n mean sd min max
export excel using "$dout/tableS1_empowerment_items.xlsx", firstrow(variables) replace
restore

*--- E.3 Table S2: mystery-client quality items ---------------------------------
* [FIX] previously summarised on the WOMAN file with no -if-: each facility counted once
*       per sampled woman (4-22 times), so n / mean / SD were wrong.
* [NOTE] Preferred: run this block on the MC VISIT-level file (n = 401 visits).
*        Fallback here: one row per facility.
* [NOTE] 32 items = readiness 13, clinical 6, MII 3, respectful 6, transparency/waiting 4.

capture drop ftag
egen byte ftag = tag(facility_id) if !missing(b_quality)
preserve
gen varname = ""
foreach s in n mean sd min max {
    gen `s' = .
}
local vars b_opening_ontime un_s2_3a_oralpill un_s2_3b_progestin un_s2_3c_econtrac ///
    un_s2_3d_mcondom un_s2_3e_fcondom un_s2_3f_injectables un_s2_3g_implant ///
    un_s2_3h_iud un_s2_3i_sdm un_s2_3j_elec un_s2_3k_water un_s2_3l_roster ///
    modern_multiple_suggest b_measure_weight b_measure_bp b_ask_history ///
    b_ask_prefer_methods b_assign_prefer_methods b_sideeffect b_switch ///
    b_handleside b_greet_respect b_repgoals b_question b_provquest ///
    b_secure_privacy b_noneof_disrespect b_publicprice b_no_informal_payment ///
    tot_counselingtime_75pct tot_wait_75pct
local i = 1
foreach v of local vars {
    quietly summarize `v' if ftag
    replace varname = "`v'" in `i'
    replace n    = r(N)    in `i'
    replace mean = r(mean) in `i'
    replace sd   = r(sd)   in `i'
    replace min  = r(min)  in `i'
    replace max  = r(max)  in `i'
    local ++i
}
keep if varname != ""
keep varname n mean sd min max
export excel using "$dout/tableS2_mc_quality_items.xlsx", firstrow(variables) replace
restore

					
*--- E.4 Supplementary Figure 1: empowerment by facility type / level -----------
* [FIX] exposure $expo (was b_empowerment); n computed (was hard-coded 1,315 / 879);
*       -graph hbar- instead of -graph bar, horizontal-; dangling "///" removed.
			
local GSZ  xsize(6) ysize(4.0)
local MARG graphregion(margin(15 15 15 15)) plotregion(margin(5 5 5 5))

quietly count if current_fp == 1 & !missing($expo_mean, current_fp_type)
local nA : display %9.0fc r(N)
local nA = strtrim("`nA'")
quietly count if $qsample & !missing($expo_mean, facility_type)
local nB : display %9.0fc r(N)
local nB = strtrim("`nB'")

graph hbar (mean) $expo_mean if current_fp == 1, over(current_fp_type) ///
    ytitle("Average empowerment score") bar(1, fcolor(navy) lcolor(navy)) ///
    legend(off) name(g_bytype, replace) ///
    title("A. Facility type among FP users (n=`nA')", size(medium)) `GSZ' `MARG'

graph hbar (mean) $expo_mean if $qsample, over(facility_type) ///
    ytitle("Average empowerment score") bar(1, fcolor(cranberry) lcolor(cranberry)) ///
    legend(off) name(g_byfacility, replace) ///
    title("B. Facility level among current users of public facilities (n=`nB')", size(medium)) `GSZ' `MARG'

graph combine g_bytype g_byfacility, row(2) imargin(0 0 5 0) iscale(1)
graph export "$dout/figS1_empowerment_by_facility.png", replace width(3000)
					
*supplementary figure 2 -- among current users* 	
export delimited using "$draw/empowerment_analysis_supp2.csv", replace
** export dataset in R and graphing in R ** 
 

*--- E.6 Supplementary Figure 3: distributions of empowerment and quality --------
* [FIX] each histogram restricted to its analytic sample.
* [NOTE] quality histogram is weighted by women; add "& ftag" for the facility distribution.
histogram $expo if s_main, percent ///
    fcolor(maroon%80) lcolor(maroon%50) lwidth(thin) title("") ///
    xtitle("Empowerment score", size(small)) ytitle("Percent (%)", size(small)) ///
    xlabel(, labsize(vsmall)) ylabel(, labsize(vsmall)) ///
    subtitle("(A) Distribution of empowerment score", size(vsmall) position(11)) ///
    graphregion(fcolor(white) lcolor(white) ifcolor(white) ilcolor(white)) ///
    plotregion(fcolor(white) lcolor(white)) scheme(s1mono) ///
    saving("$dout/hist_empowerment.gph", replace)

histogram b_quality if s_q, percent ///
    fcolor(navy%80) lcolor(navy%50) lwidth(thin) title("") ///
    xtitle("Quality score", size(small)) ytitle("Percent (%)", size(small)) ///
    xlabel(, labsize(vsmall)) ylabel(, labsize(vsmall)) ///
    subtitle("(B) Distribution of quality score", size(vsmall) position(11)) ///
    graphregion(fcolor(white) lcolor(white) ifcolor(white) ilcolor(white)) ///
    plotregion(fcolor(white) lcolor(white)) scheme(s1mono) ///
    saving("$dout/hist_quality.gph", replace)

graph combine "$dout/hist_empowerment.gph" "$dout/hist_quality.gph", ///
    rows(2) cols(1) scale(0.9) xsize(6) ysize(8) name(hist_combined, replace) ///
    graphregion(fcolor(white) lcolor(white) ifcolor(white) ilcolor(white))
graph export "$dout/figS3_hist_combined.png", replace width(3200)


/*------------------------------------------------------------------------------
  PART F. SENSITIVITY ANALYSES
------------------------------------------------------------------------------*/

*--- F.1 Empowerment quartiles ----------------------------------------------------
* [FIX] variable was named emp_quintile but xtile made quartiles; built on s_main;
*       trend test now stored and exported.
capture drop emp_quartile
xtile emp_quartile = $expo if s_main, nquantiles(4)
label variable emp_quartile "Empowerment quartile"
tabstat $expo, by(emp_quartile) stats(min max mean n)   // [CHECK] ties -> unequal groups?

bootstrap, $bsopts: logit current_fp  ib1.emp_quartile $controls_model1 if current_fp < ., or
estimates store emp_q_curfp
bootstrap, $bsopts: logit aligned_use ib1.emp_quartile $controls_model1 if current_fp < ., or
estimates store emp_q_al
bootstrap, $bsopts: logit aligned_use ib1.emp_quartile $controls_model1 if current_fp == 1, or
estimates store emp_q_al_user
bootstrap, $bsopts: logit aligned_use ib1.emp_quartile $controls_model1 if current_fp == 0, or
estimates store emp_q_al_nonuser
bootstrap, $bsopts: logit aligned_use c.emp_quartile   $controls_model1 if current_fp < ., or
estimates store emp_q_trend                                 // linear trend across quartiles

esttab emp_q_curfp emp_q_al emp_q_al_user emp_q_al_nonuser emp_q_trend ///
    using "$dout/tableS3_quartile_results.rtf", replace ///
    eform onecell ///
    mtitle("Current use" "Aligned: all" "Aligned: users" "Aligned: non-users" "Trend (all)") ///
    cells("b(fmt(2) star) ci(fmt(2))") star(* 0.10 ** 0.05 *** 0.01) ///
    note("Odds ratios; reference = lowest quartile. Bootstrapped SEs clustered at facility level")

*--- F.2 Alternative quality measure (person-centred FP; Sudhinaraset et al. 2018) -
* [FIX] exposure $expo (was b_empowerment); same fractional-logit AME as D.2 (was glm ORs),
*       so the two quality results are directly comparable; cluster count computed
*       (was hard-coded "137", but MC data cover 136 facilities).
quietly fracreg logit b_total_score_equalwgt $expo $controls_model2 if $qsample
capture drop s_altq
gen byte s_altq = e(sample)
assert inrange(b_total_score_equalwgt, 0, 1) if s_altq

preserve
keep if s_altq
bootstrap, $bsopts: ame_frac b_total_score_equalwgt $expo
estimates store alterquality_ame
local nclust_alt = e(N_clust)
restore

esttab quality_ame alterquality_ame using "$dout/tableS4_quality_alternative.rtf", replace ///
    mtitles("MC quality (main)" "Person-centred quality") ///
    cells("b(fmt(3) star) ci(fmt(3))") star(* 0.10 ** 0.05 *** 0.01) ///
    note("Average marginal effects from fractional logit models (outcomes scaled 0-1)." ///
         "Bootstrapped CIs (500 reps) clustered at facility level: `nclust_q' (main) and `nclust_alt' (alternative) clusters." ///
         "* p<0.10, ** p<0.05, *** p<0.01")

* item table for the person-centred scale
* [FIX] sample s_altq (was current_fp<. & current_fp_type==1, which included non-users).
preserve
gen varname = ""
foreach s in n mean sd min max {
    gen `s' = .
}
local vars q_elec q_water q_enough q_confiden q_hygiene q_safety q_timespent ///
    q_intro q_byname q_respect q_friendly q_care q_feeling q_questions q_attention ///
    q_bestcare q_trust q_decision q_language ///
    b_total_score_20 b_autonomy_score b_climate_score b_total_score_equalwgt
local i = 1
foreach v of local vars {
    quietly summarize `v' if s_altq
    replace varname = "`v'" in `i'
    replace n    = r(N)    in `i'
    replace mean = r(mean) in `i'
    replace sd   = r(sd)   in `i'
    replace min  = r(min)  in `i'
    replace max  = r(max)  in `i'
    local ++i
}
keep if varname != ""
keep varname n mean sd min max
export excel using "$dout/tableS5_pcfp_items.xlsx", firstrow(variables) replace
restore

*--- F.3 Alternative empowerment index (no lifecourse, no religion item) ----------
/*------------------------------------------------------------------------------
  PART F.3  SENSITIVITY: ALTERNATIVE EMPOWERMENT INDEX
  [NOTE] b_empowerment_alter = empowerment index without the lifecourse dimension
         and without the religion item in health seeking. Same models, covariates,
         and sample (s_main) as Parts A and B, so only the exposure differs.
------------------------------------------------------------------------------*/

*--- F.3.0 Check the alternative index -------------------------------------------
* [CHECK] range, missing, and how closely it tracks the main index
summarize $expo $expo_alter if s_main
count if s_main & missing($expo_alter)           // should be 0; if not, N will differ
correlate $expo $expo_alter if s_main

* [CHECK] confirm the construction (4 dimensions, health seeking with 2 items)
*         Uncomment and edit the item names if you want to rebuild/verify it:
* egen _hs2 = rowmean(b_s12_17women_re b_s12_18entitlements_re)
* gen  _alt = (b_secondary + b_economic + b_social_total + _hs2) / 4
* assert abs(_alt - $expo_alter) < 1e-6 if s_main
* drop _hs2 _alt

*--- F.3.1 Current contraceptive use, all women --------------------------------
bootstrap, $bsopts: logit current_fp $expo_alter $controls_model1 if s_main, or
estimates store current_use_alt

*--- F.3.2 Aligned use, all women -----------------------------------------------
bootstrap, $bsopts: logit aligned_use $expo_alter $controls_model1 if s_main, or
estimates store full_alt

*--- F.3.3 Aligned use, current users --------------------------------------------
bootstrap, $bsopts: logit aligned_use $expo_alter $controls_model1 if s_main & current_fp == 1, or
estimates store users_alt
di "Users (alt): failed reps = " e(N_misreps)        // [CHECK]

*--- F.3.4 Aligned use, non-users -------------------------------------------------
bootstrap, $bsopts: logit aligned_use $expo_alter $controls_model1 if s_main & current_fp == 0, or
estimates store nonusers_alt
di "Non-users (alt): failed reps = " e(N_misreps)    // [CHECK]

*--- F.3.5 Table S6: alternative index ------------------------------------------
esttab current_use_alt full_alt users_alt nonusers_alt ///
    using "$dout/tableS6_alt_empowerment.rtf", replace ///
    eform onecell ///
    mtitle("Current use" "Aligned: all" "Aligned: users" "Aligned: non-users") ///
    cells("b(fmt(2) star) ci(fmt(2))") ///
    star(* 0.10 ** 0.05 *** 0.01) ///
    note("Odds ratios. Bootstrapped SEs (500 reps) clustered at facility level." ///
         "Alternative empowerment index excludes the lifecourse dimension and the religion item.")

*--- F.3.6 Interaction with current use (mirrors Part B) ---------------------------
bootstrap, $bsopts: logit aligned_use c.$expo_alter##i.current_fp $controls_model1 if s_main, or
estimates store full_interact_alt

margins current_fp, at($expo_alter = (0(.01)1))
marginsplot, ///
    title("Predicted probability of aligned use (alternative index)") ///
    xtitle("Alternative empowerment score (0-1)") ytitle("Pr(aligned use)")
graph export "$dout/figS_interaction_margins_alt.png", replace width(3000)

margins, dydx($expo_alter) at(current_fp = (0 1))                   // probability scale
lincom $expo_alter + 1.current_fp#c.$expo_alter, or                 // OR among users

*--- F.3.7 Main vs alternative side by side (exposure row only) --------------------
* [NOTE] Rename the exposure to a common label so both indices sit in one row.
foreach m in current_use full_sumsocial users_sumsocial nonusers_sumsocial {
    estimates restore `m'
    estadd local index "Main", replace
    estimates store `m'
}
foreach m in current_use_alt full_alt users_alt nonusers_alt {
    estimates restore `m'
    estadd local index "Alternative", replace
    estimates store `m'
}

esttab current_use current_use_alt full_sumsocial full_alt ///
       users_sumsocial users_alt nonusers_sumsocial nonusers_alt ///
    using "$dout/tableS6b_main_vs_alt.rtf", replace ///
    eform keep($expo $expo_alter) ///
    rename($expo_alter $expo) varlabels($expo "Empowerment") ///
    mgroups("Current use" "Aligned: all" "Aligned: users" "Aligned: non-users", ///
            pattern(1 0 1 0 1 0 1 0)) ///
    mtitle("Main" "Alt" "Main" "Alt" "Main" "Alt" "Main" "Alt") ///
    cells("b(fmt(2) star) ci(fmt(2))") stats(N, fmt(%9.0fc)) ///
    star(* 0.10 ** 0.05 *** 0.01) ///
    note("Odds ratios for empowerment. Same sample and covariates in each pair; only the index differs.")

*--- F.4 Eight sub-dimensions (social split into 4) ------------------------------
* [NOTE] Not in Methods - add one sentence, or drop.
set seed 12345
bootstrap, $bsopts nodots: logit current_fp  $all_dims $controls_model1 if current_fp < ., or
estimates store dec8_curfp

set seed 12345
bootstrap, $bsopts nodots: logit aligned_use $all_dims $controls_model1 if current_fp < ., or
estimates store dec8_al_full

set seed 12345
bootstrap, $bsopts nodots: logit aligned_use $all_dims $controls_model1 if current_fp == 1, or
estimates store dec8_al_user

set seed 12345
bootstrap, $bsopts nodots: logit aligned_use $all_dims $controls_model1 if current_fp == 0, or
estimates store dec8_al_nonuser

make_or_plot, model(dec8_curfp)      vars($all_dims) color(ebblue)  mlabsize(*0.6) ///
    title("(A) Current FP use — all women")      save("$dout/g1_curfp.gph")
make_or_plot, model(dec8_al_full)    vars($all_dims) color(maroon)  mlabsize(*0.6) ///
    title("(B) Aligned use — all women")         save("$dout/g2_aligned_full.gph")
make_or_plot, model(dec8_al_user)    vars($all_dims) color(orange)  mlabsize(*0.6) ///
    title("(C) Aligned use — current FP users")  save("$dout/g3_aligned_user.gph")
make_or_plot, model(dec8_al_nonuser) vars($all_dims) color(emerald) mlabsize(*0.6) ///
    title("(D) Aligned use — non-users")         save("$dout/g4_aligned_nonuser.gph")

graph combine ///
    "$dout/g1_curfp.gph" "$dout/g2_aligned_full.gph" ///
    "$dout/g3_aligned_user.gph" "$dout/g4_aligned_nonuser.gph", ///
    rows(2) cols(2) graphregion(fcolor(white) lcolor(white)) ///
    imargin(tiny) xsize(10) ysize(8) scale(0.95)
graph save   "$dout/figS4_decomp_8dims.gph", replace
graph export "$dout/figS4_decomp_8dims.png", replace width(3000)

/*==============================================================================
  END OF FILE
==============================================================================*/

