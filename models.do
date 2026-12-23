/*==============================================================================
  PROJECT : SAFI-FP baseline - women's empowerment, FP quality of care, FP use
  FILE    : empowerment_analysis_revised.do
  PURPOSE : Estimate associations between women's empowerment and
            (1) aligned contraceptive use (primary), and (2) quality of care (secondary)
              PART 0. Setup             -> paths, packages, data, globals, programs
              PART A. Main models       -> current use and aligned use ~ empowerment (Table 2)
              PART B. Effect modification -> empowerment x current use (exploratory - MERGED WITH PART A)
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

/*ssc install grstyle, replace
ssc install palettes, replace
ssc install colrspace, replace

grstyle init
grstyle set plain, horizontal grid    // clean base: no shading, light gridlines
grstyle set color tableau             // palette (other options below)
grstyle set color tableau, opacity(80): p#markfill   // slightly see-through markers
grstyle set legend 6, nobox           // legend at the bottom, no box
grstyle set symbol                    // a different marker shape for each series
grstyle set lpattern                  // a different line pattern for each series
grstyle set linewidth 0.6pt: plineplot
grstyle set margin "3 3 3 3": graph
*/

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
keep if _merge == 3

*--- 0.5 Variable lists -------------------------------------------------------
* [NOTE] Main exposure = b_empowerment_social_sum: 5 equally weighted dimensions
*        (education, employment, lifecourse, social, health). Do NOT use b_empowerment
*        (8 parts; gives the social sub-dimensions 4/8 of the weight).

global expo      b_empowerment_social_sum
global expo_alter b_empowerment_alter
global expo_mean b_empowerment_mean
global expo_std b_empowerment_sd
global expo_alter_std b_empowerment_alter_sd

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
  PART A. MAIN MODELS: current use and aligned use ~ empowerment   (Table 3)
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
di "Users: failed reps = " e(N_misreps)           

*--- A.4 Aligned use, non-users -------------------------------------------------
bootstrap, $bsopts: logit aligned_use $expo_mean $controls_model1 if current_fp == 0, or
estimates store nonusers_sumsocial
di "Non-users: failed reps = " e(N_misreps)       

*--- A.5 Pooled model with interaction ------------------------------------------
bootstrap, $bsopts: logit aligned_use c.$expo_mean##i.current_fp $controls_model1 if current_fp < ., or
estimates store full_sumsocial_interact

*--- A.6 Table 3 (main result table): 5 models -----------------------------------
* [MOVED] after B.1 so the interaction model exists

local E $expo_mean
esttab current_use full_sumsocial users_sumsocial nonusers_sumsocial full_sumsocial_interact ///
    using "$dout/table2_aligned_results.csv", replace plain                    ///
    eform nobaselevels noomitted                                               ///
    cells(`"b(fmt(2) star) ci(fmt(2) par("(" "-" ")"))"')                      ///
    wide nonumbers                                                             ///
    mtitles("Current use" "Aligned: all" "Aligned: users" "Aligned: non-users" "Aligned: interaction") ///
    collabels("OR" "95% CI")                                                   ///
    order(`E' 1.current_fp 1.current_fp#c.`E' c.`E'#1.current_fp)              ///
    coeflabels(`E' "Empowerment score (0-1)"                                   ///
               1.current_fp "Currently using FP"                               ///
               1.current_fp#c.`E' "Empowerment x currently using"              ///
               c.`E'#1.current_fp "Empowerment x currently using")             ///
    star(* 0.10 ** 0.05 *** 0.01)                                              ///
    stats(N, fmt(0) labels("N"))                                               ///
    note("Odds ratios. Bootstrapped SEs (500 reps) clustered at facility level. Column 5: empowerment OR refers to non-users; interaction term is the ratio of ORs (users vs non-users).")
 
*--- A.1 Current contraceptive use, all women -----------------------------------
* [PR] modified Poisson (log link); bootstrap SEs replace robust variance
bootstrap, $bsopts: poisson current_fp $expo_mean $controls_model1 if current_fp < ., irr
estimates store current_use

*--- A.2 Aligned use, all women (PRIMARY MODEL) ---------------------------------
bootstrap, $bsopts: poisson aligned_use $expo_mean $controls_model1 if current_fp < ., irr
estimates store full_sumsocial

* analytic-sample flag used by every descriptive table and figure
capture drop s_main
gen byte s_main = e(sample)
label variable s_main "Analytic sample, aligned-use model"
di "Primary model: N = " e(N) ", clusters = " e(N_clust) ", failed reps = " e(N_misreps)

*--- A.3 Aligned use, current users ---------------------------------------------
bootstrap, $bsopts: poisson aligned_use $expo_mean $controls_model1 if current_fp == 1, irr
estimates store users_sumsocial
di "Users: failed reps = " e(N_misreps)

*--- A.4 Aligned use, non-users -------------------------------------------------
bootstrap, $bsopts: poisson aligned_use $expo_mean $controls_model1 if current_fp == 0, irr
estimates store nonusers_sumsocial
di "Non-users: failed reps = " e(N_misreps)

*--- A.5 Pooled model with interaction ------------------------------------------
bootstrap, $bsopts: poisson aligned_use c.$expo_mean##i.current_fp $controls_model1 if current_fp < ., irr
estimates store full_sumsocial_interact

*--- A.6 Table 3 (main result table): 5 models -----------------------------------
local E $expo_mean
esttab current_use full_sumsocial users_sumsocial nonusers_sumsocial full_sumsocial_interact ///
    using "$dout/table2_aligned_results.csv", replace plain                    ///
    eform nobaselevels noomitted                                               ///
    cells(`"b(fmt(2) star) ci(fmt(2) par("(" "-" ")"))"')                      ///
    wide nonumbers                                                             ///
    mtitles("Current use" "Aligned: all" "Aligned: users" "Aligned: non-users" "Aligned: interaction") ///
    collabels("aPR" "95% CI")                                                  ///
    order(`E' 1.current_fp 1.current_fp#c.`E' c.`E'#1.current_fp)              ///
    coeflabels(`E' "Empowerment score (0-1)"                                   ///
               1.current_fp "Currently using FP"                               ///
               1.current_fp#c.`E' "Empowerment x currently using"              ///
               c.`E'#1.current_fp "Empowerment x currently using")             ///
    star(* 0.10 ** 0.05 *** 0.01)                                              ///
    stats(N, fmt(0) labels("N"))                                               ///
    note("Adjusted prevalence ratios from modified Poisson regression (log link). Bootstrapped SEs (500 reps) clustered at facility level. Column 5: empowerment aPR refers to non-users; interaction term is the ratio of aPRs (users vs non-users).")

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
  PART C. EMPOWERMENT DIMENSIONS IN ONE MODEL   (Figure 1)
  [NOTE] Modified Poisson (log link, bootstrap SEs) -> prevalence ratios (PR)
         Composite replaced by its 5 dimensions, same covariates as Part A.
------------------------------------------------------------------------------*/

*--- C.0 make new function for graph --------------------------------------------------------- 

capture program drop make_pr_plot
 program define make_pr_plot
    syntax, MODEL(name) VARS(string) TITLE(string) SAVE(string) COLOR(string) ///
        [MLABSIZE(string) XRANGE(string) XLABEL(string) XTITLE(string)]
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

    * --- automatic range from this model's CIs if none supplied ---
    if "`xrange'" == "" {
        quietly summarize lb
        local lo = max(0, floor(r(min)*4)/4 - 0.25)
        quietly summarize ub
        local hi = ceil(r(max)*4)/4 + 0.25
        local xrange "`lo' `hi'"
        if "`xlabel'" == "" {
            local w = `hi' - `lo'
            local step = cond(`w' > 3, 1, cond(`w' > 1.5, 0.5, 0.25))
            local xlabel "`lo'(`step')`hi'"
        }
    }
    if "`xlabel'" == "" local xlabel "`xrange'"

    twoway ///
        (rcap lb ub y, horizontal lcolor(`color') lwidth(medthick) msize(medlarge)) ///
        (scatter y or, msymbol(D) msize(medium) mcolor(`color')) ///
        (scatter y or, msymbol(none) mlabel(label) mlabposition(12) mlabgap(2) ///
            mlabsize(`mlabsize') mlabcolor(black)), ///
        xline(1, lcolor(gs8) lpattern(dash) lwidth(thin)) ///
        xscale(range(`xrange')) xlabel(`xlabel', format(%4.2f) labsize(vsmall) grid glcolor(gs15)) ///
        ylabel(`ylabels', labsize(vsmall) angle(0) nogrid) yscale(range(0.4 `=`nv'+0.7')) ///
        ytitle("") xtitle(`"`xtitle'"', size(vsmall)) legend(off) scheme(s1mono) ///
        graphregion(fcolor(white) lcolor(white) margin(l=25)) ///
        plotregion(fcolor(white) lcolor(white) style(none) margin(zero)) ///
        xsize(6.5) ysize(4) title(`"`title'"', size(small) position(11)) ///
        saving(`"`save'"', replace)
    restore
end


*--- C.1 Models -----------------------------------------------------------------
set seed 12345
bootstrap, $bsopts nodots: poisson current_fp  $all_dims5 $controls_model1 if current_fp < ., irr
estimates store dec5_curfp

set seed 12345
bootstrap, $bsopts nodots: poisson aligned_use $all_dims5 $controls_model1 if current_fp < ., irr
estimates store dec5_al_full

set seed 12345
bootstrap, $bsopts nodots: poisson aligned_use $all_dims5 $controls_model1 if current_fp == 1, irr
estimates store dec5_al_user

set seed 12345
bootstrap, $bsopts nodots: poisson aligned_use $all_dims5 $controls_model1 if current_fp == 0, irr
estimates store dec5_al_nonuser

*--- C.2 Panels -----------------------------------------------------------------

local prx xrange(0.5 1.5) xlabel(0.5(0.25)1.5) xtitle("Prevalence ratio (95% CI)")

make_pr_plot, model(dec5_curfp)      vars($all_dims5) color(ebblue)  `prx' ///
    title("(A) Current FP use — all women")      save("$dout/g1_curfpMain_pr.gph")
make_pr_plot, model(dec5_al_full)    vars($all_dims5) color(maroon)  `prx' ///
    title("(B) Aligned use — all women")         save("$dout/g2_aligned_fullMain_pr.gph")
make_pr_plot, model(dec5_al_user)    vars($all_dims5) color(orange)  `prx' ///
    title("(C) Aligned use — current FP users")  save("$dout/g3_aligned_userMain_pr.gph")
make_pr_plot, model(dec5_al_nonuser) vars($all_dims5) color(emerald) `prx' ///
    title("(D) Aligned use — non-users")         save("$dout/g4_aligned_nonuserMain_pr.gph")

*--- C.3 Figure 1 ---------------------------------------------------------------
graph combine ///
    "$dout/g1_curfpMain_pr.gph" "$dout/g2_aligned_fullMain_pr.gph" ///
    "$dout/g3_aligned_userMain_pr.gph" "$dout/g4_aligned_nonuserMain_pr.gph", ///
    rows(2) cols(2) graphregion(fcolor(white) lcolor(white)) ///
    imargin(tiny) xsize(10) ysize(8) scale(0.95)
graph save   "$dout/fig1_decomp_4models_pr.gph", replace
graph export "$dout/fig1_decomp_4models_pr.png", replace width(3000)

 
/*------------------------------------------------------------------------------
  PART D. QUALITY OF CARE ~ EMPOWERMENT
------------------------------------------------------------------------------*/

*--- D.1 Fix the MC-quality analytic sample -------------------------------------
quietly fracreg logit quality $expo_mean $controls_model2 if $qsample
capture drop s_q
gen byte s_q = e(sample)
label variable s_q "Analytic sample, MC quality model"
assert inrange(quality, 0, 1) if s_q          // fractional logit needs 0 <= y <= 1

*--- D.2 Fractional logit, bootstrapped AMEs for all covariates (Table 3) -------
capture program drop ame_frac_all
program define ame_frac_all, eclass
    fracreg logit `0'
    margins, dydx(*) post
end

preserve
keep if s_q
bootstrap, $bsopts: ame_frac_all quality $expo_mean $controls_model2
estimates store quality_ame_all
restore

*--- D.3 Perceived quality  ---
bootstrap, $bsopts: logit b_perceived_fac_best $expo_mean $controls_model2 if s_q, or
estimates store perceived_q

*--- export  ---
esttab quality_ame_all perceived_q using "$dout/table3_quality.csv", replace plain ///
    eform(0 1) label nobaselevels ///
    cells(`"b(fmt(2) star) ci(fmt(2) par("(" "; " ")"))"') ///
    wide nonumbers ///
    mtitles("Quality score (AME)" "Visited best-ranked facility (OR)") ///
    collabels("Estimate" "95% CI") ///
    star(* 0.10 ** 0.05 *** 0.01) ///
    stats(N N_clust, fmt(0 0) labels("N" "Facility clusters")) ///
    title("Association between empowerment and quality of care") ///
    note("Model 1: fractional logit, average marginal effects (change in quality score, 0-1). Model 2: logistic regression, odds ratios. Bootstrapped 95% CIs (500 reps) clustered at facility level.")
 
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
cap mkdir "$dout"

* 1) Table 1
table1 if s_main, ///
    vars(LivingChildren_re contn %4.1f \ wealth_quintile cat %4.1f \ age_cat cat \ ///
         CurrentlyMarried cat \ b_secondary bin \ b_employment bin \ b_paid_employment bin \ ///
         b_firstsex_age18above bin \ b_agecohab bin \ any_fpuse bin \ current_fp bin \ ///
         distance_close bin \ aligned_use bin \ b_empowerment_social_sum contn %4.2f \ ///
         quality contn %4.2f \ current_fp_type cat \ subcounty cat) ///
    mis saving("$dout/table1.xlsx", replace)

* 2) N per variables (within s_main, non-missingness Ns)  
local vlist LivingChildren_re wealth_quintile age_cat CurrentlyMarried b_secondary ///
    b_employment b_paid_employment b_firstsex_age18above b_agecohab any_fpuse ///
    current_fp distance_close aligned_use b_empowerment_social_sum quality ///
    current_fp_type subcounty

tempname h
tempfile ntab
postfile `h' str32 variable str244 label N N_missing using `ntab', replace
foreach v of local vlist {
    quietly count if s_main & !missing(`v')
    local n = r(N)
    quietly count if s_main & missing(`v')
    local m = r(N)
    local lab : variable label `v'
    post `h' ("`v'") (`"`lab'"') (`n') (`m')
}
postclose `h'

preserve
use `ntab', clear
list, noobs sep(0)
export excel using "$dout/table1.xlsx", sheet("N", replace) firstrow(variables)
restore

*--- E.3 Table S2: mystery-client quality items(facility level) ---------------------------------
 
preserve
use "$data\mc_visit_items.dta", clear      // 401 visits

* quality items (32)  
local d1 b_opening_ontime_fac un_s2_3a_oralpill un_s2_3b_progestin un_s2_3c_econtrac ///
    un_s2_3d_mcondom un_s2_3e_fcondom un_s2_3f_injectables un_s2_3g_implant ///
    un_s2_3h_iud un_s2_3i_sdm un_s2_3j_elec un_s2_3k_water un_s2_3l_roster
local d2 modern_multiple_suggest b_measure_weight b_measure_bp b_ask_history ///
    b_ask_prefer_methods b_assign_prefer_methods
local d3 b_sideeffect b_switch b_handleside
local d4 b_greet_respect b_repgoals b_question b_provquest b_secure_privacy b_noneof_disrespect
local d5 b_publicprice b_no_informal_payment tot_counselingtime_75pct tot_wait_75pct

local n1 "Facility readiness"
local n2 "Clinical assessment"
local n3 "Method Information Index"
local n4 "Respectful care"
local n5 "Transparency and waiting"

local allitems `d1' `d2' `d3' `d4' `d5'

* 1) save labels
local j = 0
foreach v of local allitems {
    local ++j
    local lab`j' : variable label `v'
}

* 2) change MC visits to facility-level 
collapse (mean) `allitems', by(current_fp_name)
count                                       // 136 facilities

* 3) descriptives per facilities 
tempname h
tempfile s2
postfile `h' str40 domain str32 varname str244 label ///
    n mean sd min max using `s2', replace
local j = 0
foreach k of numlist 1/5 {
    foreach v of local d`k' {
        local ++j
        quietly summarize `v'
        post `h' ("`n`k''") ("`v'") (`"`lab`j''"') ///
            (r(N)) (r(mean)) (r(sd)) (r(min)) (r(max))
    }
}
postclose `h'

* 4) print and save 
use `s2', clear
format mean sd min max %5.2f
list domain varname n mean sd min max, noobs sepby(domain) abbreviate(20)
export excel using "$dout/tableS2_mc_quality_items.csv", firstrow(variables) replace
restore 
 
*--- E.2 Table S4: empowerment items --------------------------------------------
* [FIX] sample s_main (was current_fp<.).
* [NOTE] Methods say "Table 1 presented the full list of empowerment indicators" - this
*        list is a supplementary table; fix the reference.
preserve
gen varname = ""
foreach s in n mean sd min max {
    gen `s' = .
}
local vars b_secondary b_firstsex_age18above b_agecohab b_employment b_paid_employment ///
    s12_23womgrp  s12_24help s12_25improve                                 /// social participation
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
export excel using "$dout/tableS4_empowerment_items.csv", firstrow(variables) replace
restore

*--- E.3 Supplementary Figure 1: distributions of empowerment and quality --------

* [NOTE] each histogram restricted to its analytic sample. quality histogram is weighted by women; add "& ftag" for the facility distribution.

*--- (A) Empowerment ---
summarize $expo_mean if s_main, meanonly
local m1 = r(mean)
local m1s : display %4.2f `m1'

tempvar h x
twoway__histogram_gen $expo_mean if s_main, percent gen(`h' `x')
summarize `h', meanonly
local y1 = r(max) * 1.2
drop `h' `x'

histogram $expo_mean if s_main, percent ///
    fcolor(maroon%80) lcolor(maroon%50) lwidth(thin) title("") ///
    xline(`m1', lcolor(black) lpattern(dash) lwidth(medthin)) ///
    text(`y1' `m1' " Mean = `m1s'", place(e) size(vsmall) color(black)) ///
    xtitle("Empowerment score", size(small)) ytitle("Percent (%)", size(small)) ///
    xlabel(, labsize(vsmall)) ylabel(, labsize(vsmall)) ///
    subtitle("(A) Distribution of empowerment score", size(vsmall) position(11)) ///
    graphregion(fcolor(white) lcolor(white) ifcolor(white) ilcolor(white)) ///
    plotregion(fcolor(white) lcolor(white)) scheme(s1mono) ///
    saving("$dout/hist_empowerment.gph", replace)

*--- (B) Quality ---
summarize quality if s_q, meanonly
local m2 = r(mean)
local m2s : display %4.2f `m2'

tempvar h x
twoway__histogram_gen quality if s_q, percent gen(`h' `x')
summarize `h', meanonly
local y2 = r(max) * 1.2
drop `h' `x'

histogram quality if s_q, percent ///
    fcolor(navy%80) lcolor(navy%50) lwidth(thin) title("") ///
    xline(`m2', lcolor(black) lpattern(dash) lwidth(medthin)) ///
    text(`y2' `m2' " Mean = `m2s'", place(e) size(vsmall) color(black)) ///
    xtitle("Quality score", size(small)) ytitle("Percent (%)", size(small)) ///
    xlabel(, labsize(vsmall)) ylabel(, labsize(vsmall)) ///
    subtitle("(B) Distribution of quality score", size(vsmall) position(11)) ///
    graphregion(fcolor(white) lcolor(white) ifcolor(white) ilcolor(white)) ///
    plotregion(fcolor(white) lcolor(white)) scheme(s1mono) ///
    saving("$dout/hist_quality.gph", replace)

*--- Combine ---
graph combine "$dout/hist_empowerment.gph" "$dout/hist_quality.gph", ///
    rows(2) cols(1) scale(0.9) xsize(6) ysize(8) name(hist_combined, replace) ///
    graphregion(fcolor(white) lcolor(white) ifcolor(white) ilcolor(white))

graph save hist_combined "$dout/figS1_hist_combined.gph", replace

graph export "$dout/figS1_hist_combined.png", replace width(3200)
					
*--- E.4 Supplementary Figure 3: empowerment by facility type / level -----------
  			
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
    title("A. Facility type among FP users (n=`nA')", size(medium)) ///
    note("Note: Of the 1,315 FP users, 19 could not identify the name of the public facility they ever visited.", ///
         size(vsmall) span) ///
    `GSZ' `MARG'

graph hbar (mean) $expo_mean if $qsample, over(facility_type) ///
    ytitle("Average empowerment score") bar(1, fcolor(cranberry) lcolor(cranberry)) ///
    legend(off) name(g_byfacility, replace) ///
    title("B. Facility level among current users of public facilities (n=`nB')", size(medium)) `GSZ' `MARG'

graph combine g_bytype g_byfacility, row(2) imargin(0 0 5 0) iscale(0.85)  
graph save FS4_bar_combined "$dout/figS3_hist_combined.gph", replace
graph export "$dout/figS3_hist_combined.png", replace width(3000)
					
*supplementary figure S5 -- among current users* 	
export delimited using "$draw/empowerment_analysis_supp5.csv", replace
** export dataset in R and graphing in R ** 
 
/*------------------------------------------------------------------------------
  PART F. SENSITIVITY ANALYSES
------------------------------------------------------------------------------*/

*--- F.1 Empowerment quartiles (Table S5) ----------------------------------------------------

capture drop emp_q4
xtile emp_q4 = $expo_mean if current_fp < . & !missing(aligned_use), nquantiles(4)
label define q_lbl 1 "Q1 (lowest)" 2 "Q2" 3 "Q3" 4 "Q4 (highest)", replace
label values emp_q4 q_lbl
label variable emp_q4 "Empowerment quartile (emp_mean)"

global emp_quartile emp_q4

ssc install estout, replace     // once

*--- (1) Full sample, no interaction ------------------------------------------
bootstrap, $bsopts: logit aligned_use i.$emp_quartile $controls_model1 if current_fp < .
estadd local ctrl "Yes"
estimates store m1

*--- (2) Not currently using FP ------------------------------------------------
bootstrap, $bsopts: logit aligned_use i.$emp_quartile $controls_model1 if current_fp == 0
estadd local ctrl "Yes"
estimates store m2

*--- (3) Currently using FP ----------------------------------------------------
bootstrap, $bsopts: logit aligned_use i.$emp_quartile $controls_model1 if current_fp == 1
estadd local ctrl "Yes"
estimates store m3

*--- (4) Pooled with interaction ----------------------------------------------
bootstrap, $bsopts: logit aligned_use i.$emp_quartile##i.current_fp $controls_model1 if current_fp < .
testparm i.$emp_quartile#i.current_fp
estadd scalar p_int = r(p)
estadd local ctrl "Yes"
estimates store m4

*--- One table ------------------------------------------------------------------

local Q $emp_quartile
local TABOPTS eform nobaselevels noomitted nonumbers eqlabels(none) collabels(none) ///
    cells(b(fmt(2) star) ci(fmt(2) par("[" " - " "]")))                        ///
    mtitles("Full sample" "Not using FP" "Using FP" "Interaction")             ///
    keep(2.`Q' 3.`Q' 4.`Q' 1.current_fp 2.`Q'#1.current_fp 3.`Q'#1.current_fp 4.`Q'#1.current_fp) ///
    order(2.`Q' 3.`Q' 4.`Q' 1.current_fp 2.`Q'#1.current_fp 3.`Q'#1.current_fp 4.`Q'#1.current_fp) ///
    coeflabels(2.`Q' "Q2 (vs Q1)" 3.`Q' "Q3 (vs Q1)" 4.`Q' "Q4 (vs Q1)"        ///
               1.current_fp "Currently using FP"                               ///
               2.`Q'#1.current_fp "Q2 x currently using"                       ///
               3.`Q'#1.current_fp "Q3 x currently using"                       ///
               4.`Q'#1.current_fp "Q4 x currently using")                      ///
    stats(ctrl p_int N, labels("Controls" "Joint test of interaction (p)" "Observations") ///
          fmt(%s %9.3f %9.0f))                                                 ///
    star(* 0.05 ** 0.01 *** 0.001)                                             ///
    note("Odds ratios with 95% bootstrap CIs in brackets. Reference: Q1 (lowest empowerment). * p<0.05; ** p<0.01; *** p<0.001") ///
    nolegend

esttab m1 m2 m3 m4, `TABOPTS'
esttab m1 m2 m3 m4 using "$dout/tableS_effectmod.csv", `TABOPTS' replace

*--- F.1 Empowerment quartiles (by poisson model, Table S5) ----------------------------------------------------

capture drop emp_q4
xtile emp_q4 = $expo_mean if current_fp < . & !missing(aligned_use), nquantiles(4)
label define q_lbl 1 "Q1 (lowest)" 2 "Q2" 3 "Q3" 4 "Q4 (highest)", replace
label values emp_q4 q_lbl
label variable emp_q4 "Empowerment quartile (emp_mean)"

global emp_quartile emp_q4

* ssc install estout, replace     // once

*--- (1) Full sample, no interaction ------------------------------------------
set seed 12345
bootstrap, $bsopts: poisson aligned_use i.$emp_quartile $controls_model1 if current_fp < ., irr
estadd local ctrl "Yes"
estimates store m1

*--- (2) Not currently using FP ------------------------------------------------
set seed 12345
bootstrap, $bsopts: poisson aligned_use i.$emp_quartile $controls_model1 if current_fp == 0, irr
estadd local ctrl "Yes"
estimates store m2

*--- (3) Currently using FP ----------------------------------------------------
set seed 12345
bootstrap, $bsopts: poisson aligned_use i.$emp_quartile $controls_model1 if current_fp == 1, irr
estadd local ctrl "Yes"
estimates store m3

*--- (4) Pooled with interaction ----------------------------------------------
set seed 12345
bootstrap, $bsopts: poisson aligned_use i.$emp_quartile##i.current_fp $controls_model1 if current_fp < ., irr
testparm i.$emp_quartile#i.current_fp
estadd scalar p_int = r(p)
estadd local ctrl "Yes"
estimates store m4

*--- Table (exponentiated = prevalence ratios) --------------------------------
esttab m1 m2 m3 m4, eform ci(2) b(2) ///
    keep(*.$emp_quartile *.$emp_quartile#*.current_fp 1.current_fp) ///
    stats(N ctrl p_int, labels("N" "Controls" "p (interaction)") fmt(0 0 3)) ///
    mtitles("Full" "Non-users" "Users" "Interaction") ///
    title("Prevalence ratios for aligned use by empowerment quartile") ///
    star(* 0.10 ** 0.05 *** 0.01)
 


*------------------------------------------------------------------------------
*--- F.2 Alternative quality measure (person-centred FP; Sudhinaraset et al. 2018) -
* [FIX] exposure $expo (was b_empowerment); same fractional-logit AME as D.2 (was glm ORs),
*       so the two quality results are directly comparable; cluster count computed
*       (was hard-coded "137", but MC data cover 136 facilities).
capture program drop ame_frac_all
program define ame_frac_all, eclass
    fracreg logit `0'
    margins, dydx(*) post
end

preserve
keep if s_altq
bootstrap, $bsopts: ame_frac_all b_total_score_equalwgt $expo_mean $controls_model2
estimates store alterquality_ame_all
local nclust_alt = e(N_clust)
restore

esttab alterquality_ame_all using "$dout/tableS8_quality_alternative.csv", replace plain ///
    nobaselevels noomitted wide nonumbers                                      ///
    mtitles("Person-centred quality")                                          ///
    cells(`"b(fmt(2) star) ci(fmt(2) par("" " to " ""))"')                     ///
    collabels("AME" "95% CI")                                                  ///
    order(b_empowerment_mean LivingChildren_re *.wealth_quintile age          ///
          1.CurrentlyMarried *.subcounty 1.distance_close)                    ///
    coeflabels(b_empowerment_mean "Empowerment (b)"                            ///
               LivingChildren_re  "Number of living children"                  ///
               2.wealth_quintile  "  Poorer"                                   ///
               3.wealth_quintile  "  Middle"                                   ///
               4.wealth_quintile  "  Richer"                                   ///
               5.wealth_quintile  "  Richest"                                  ///
               age                "Age"                                        ///
               1.CurrentlyMarried "Currently married (ref. single)"            ///
               2.subcounty "  2" 3.subcounty "  3" 4.subcounty "  4"           ///
               5.subcounty "  5" 6.subcounty "  6" 7.subcounty "  7"           ///
               1.distance_close   "Reported facility proximity (d)")           ///
    refcat(2.wealth_quintile "Household wealth quintile (c) (ref. poorest)"    ///
           2.subcounty       "Sub-county (ref. sub-county 1)", nolabel)        ///
    star(* 0.10 ** 0.05 *** 0.01)                                              ///
    stats(N, fmt(0) labels("Observations"))                                    ///
    note("Average marginal effects from fractional logit model (outcome scaled 0-1)." ///
         "Bootstrapped 95% CIs (500 reps) clustered at facility level (`nclust_alt' clusters)." ///
         "* p<0.10; ** p<0.05; *** p<0.01")

* item table for the person-centred scale
preserve
gen varname = ""
foreach s in n mean sd min max {
    gen `s' = .
}
local vars q_elec q_water q_enough q_confiden q_hygiene q_safety q_timespent ///
    q_intro q_byname q_respect q_friendly q_care q_feeling q_questions q_attention ///
    q_bestcare q_trust q_decision q_language ///
    b_autonomy_score b_climate_score b_total_score_equalwgt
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
export delimited using "$dout/tableS7_pcfp_items.csv", replace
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
summarize $expo_mean $expo_alter if s_main
count if s_main & missing($expo_alter)           // should be 0; if not, N will differ
correlate $expo_mean $expo_alter if s_main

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

*--- F.3.5 Table S6: alternative index ---
esttab current_use_alt full_alt users_alt nonusers_alt ///
    using "$dout/tableS6_alt_empowerment.csv", replace plain ///
    eform nobaselevels ///
    cells(`"b(fmt(2) star) ci(fmt(2) par("(" "-" ")"))"') ///
    wide nonumbers mtitles("Current use" "Aligned: all" "Aligned: users" "Aligned: non-users") ///
    collabels("OR" "95% CI") ///
    star(* 0.10 ** 0.05 *** 0.01) ///
    stats(N, fmt(0) labels("N")) ///
    note("Odds ratios. Bootstrapped SEs (500 reps) clustered at facility level. Alternative empowerment index excludes the life course dimension and the religion item.")

*--- F.3.6 Interaction with current use (mirrors Part A) ---------------------------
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

*--- F.4 Figure S2 Eight sub-dimensions, (social split into 4) ------------------------------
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
graph save   "$dout/figS2_decomp_8dims.gph", replace
graph export "$dout/figS2_decomp_8dims.png", replace width(3000)
 
 
*--- F.5.0 Check the standardized indices ---------------------------------------
*===============================================================================
* F.5 STANDARDIZED INDICES (per 1 SD): main ($expo_std) and alternative
*     ($expo_alter_std). Logistic regression (odds ratios).
*     Four stratified models + pooled interaction model, exported as one
*     5-column table per index (same layout as A.6).
* Requires: s_main (created in A.2), `sd_main_txt' and `sd_alt_txt' (F.5.0)
*===============================================================================

foreach idx in main alt {

    if "`idx'" == "main" {
        local E    $expo_std
        local sfx  sd
        local lab  "Empowerment (per 1 SD)"
        local desc "main index"
        local tag  "Main"
    }
    else {
        local E    $expo_alter_std
        local sfx  alt_sd
        local lab  "Alternative empowerment (per 1 SD)"
        local desc "alternative index (excludes the life course dimension and the religion item)"
        local tag  "Alt"
    }

    *--- F.5.1 Current contraceptive use, all women -----------------------------
    bootstrap, $bsopts: logit current_fp `E' $controls_model1 if s_main, or
    estimates store current_use_`sfx'

    *--- F.5.2 Aligned use, all women -------------------------------------------
    bootstrap, $bsopts: logit aligned_use `E' $controls_model1 if s_main, or
    estimates store full_`sfx'
    di "`tag' (SD), all: N = " e(N) ", clusters = " e(N_clust) ", failed reps = " e(N_misreps)

    *--- F.5.3 Aligned use, current users ---------------------------------------
    bootstrap, $bsopts: logit aligned_use `E' $controls_model1 if s_main & current_fp == 1, or
    estimates store users_`sfx'
    di "`tag' (SD), users: failed reps = " e(N_misreps)             // [CHECK]

    *--- F.5.4 Aligned use, non-users -------------------------------------------
    bootstrap, $bsopts: logit aligned_use `E' $controls_model1 if s_main & current_fp == 0, or
    estimates store nonusers_`sfx'
    di "`tag' (SD), non-users: failed reps = " e(N_misreps)         // [CHECK]

    *--- F.5.5 Pooled model with interaction ------------------------------------
    bootstrap, $bsopts: logit aligned_use c.`E'##i.current_fp $controls_model1 if s_main, or
    estimates store full_interact_`sfx'
    di "`tag' (SD), interaction: failed reps = " e(N_misreps)       // [CHECK]

    *--- F.5.6 Table S7 (`tag'): 5 models --------------------------------------
    esttab current_use_`sfx' full_`sfx' users_`sfx' nonusers_`sfx' full_interact_`sfx' ///
        using "$dout/tableS7_std_`idx'_results_logit.csv", replace plain       ///
        eform nobaselevels noomitted                                           ///
        cells(`"b(fmt(2) star) ci(fmt(2) par("(" "-" ")"))"')                  ///
        wide nonumbers                                                         ///
        mtitles("Current use" "Aligned: all" "Aligned: users" "Aligned: non-users" "Aligned: interaction") ///
        collabels("aOR" "95% CI")                                              ///
        order(`E' 1.current_fp 1.current_fp#c.`E' c.`E'#1.current_fp)          ///
        coeflabels(`E' "`lab'"                                                 ///
                   1.current_fp "Currently using FP"                           ///
                   1.current_fp#c.`E' "Empowerment x currently using"          ///
                   c.`E'#1.current_fp "Empowerment x currently using")         ///
        star(* 0.10 ** 0.05 *** 0.01)                                          ///
        stats(N, fmt(0) labels("N"))                                           ///
        note("Adjusted odds ratios per 1 SD increase in the `desc' (1 SD = `sd_`idx'_txt'' on the 0-1 scale), from logistic regression. Bootstrapped SEs (500 reps) clustered at facility level. Column 5: empowerment aOR refers to non-users; interaction term is the ratio of aORs (users vs non-users).")

    *--- F.5.7 Interaction follow-up (figure + per-group effects) ---------------
    * [NOTE] at() is in SD units. Check min/max from F.5.0 and trim -2/+2 if
    *        the tails are sparse.
    estimates restore full_interact_`sfx'

    margins current_fp, at(`E' = (-2(.1)2))
    marginsplot, ///
        title("Predicted probability of aligned use (`desc', standardized)") ///
        xtitle("Empowerment (SD from mean)") ytitle("Pr(aligned use)")
    graph export "$dout/figS_interaction_margins_`idx'_sd_logit.png", replace width(3000)

    margins, dydx(`E') at(current_fp = (0 1))                   // change in Pr per 1 SD
    lincom `E', or                                               // aOR per 1 SD, non-users
    lincom `E' + 1.current_fp#c.`E', or                          // aOR per 1 SD, users
}

 
*===============================================================================
* F.5 STANDARDIZED INDICES (per 1 SD): main ($expo_std) and alternative
*     ($expo_alter_std). Same structure as A.1-A.6: four stratified models +
*     pooled interaction model, exported as one 5-column table per index.
* [PR] modified Poisson (log link); bootstrap SEs replace robust variance
* Requires: s_main (created in A.2), `sd_main_txt' and `sd_alt_txt' (F.5.0)
*===============================================================================

foreach idx in main alt {

    if "`idx'" == "main" {
        local E    $expo_std
        local sfx  sd
        local lab  "Empowerment (per 1 SD)"
        local desc "main index"
        local tag  "Main"
    }
    else {
        local E    $expo_alter_std
        local sfx  alt_sd
        local lab  "Alternative empowerment (per 1 SD)"
        local desc "alternative index (excludes the life course dimension and the religion item)"
        local tag  "Alt"
    }

    *--- F.5.1 Current contraceptive use, all women -----------------------------
    bootstrap, $bsopts: poisson current_fp `E' $controls_model1 if s_main, irr
    estimates store current_use_`sfx'

    *--- F.5.2 Aligned use, all women -------------------------------------------
    bootstrap, $bsopts: poisson aligned_use `E' $controls_model1 if s_main, irr
    estimates store full_`sfx'
    di "`tag' (SD), all: N = " e(N) ", clusters = " e(N_clust) ", failed reps = " e(N_misreps)

    *--- F.5.3 Aligned use, current users ---------------------------------------
    bootstrap, $bsopts: poisson aligned_use `E' $controls_model1 if s_main & current_fp == 1, irr
    estimates store users_`sfx'
    di "`tag' (SD), users: failed reps = " e(N_misreps)             // [CHECK]

    *--- F.5.4 Aligned use, non-users -------------------------------------------
    bootstrap, $bsopts: poisson aligned_use `E' $controls_model1 if s_main & current_fp == 0, irr
    estimates store nonusers_`sfx'
    di "`tag' (SD), non-users: failed reps = " e(N_misreps)         // [CHECK]

    *--- F.5.5 Pooled model with interaction ------------------------------------
    bootstrap, $bsopts: poisson aligned_use c.`E'##i.current_fp $controls_model1 if s_main, irr
    estimates store full_interact_`sfx'
    di "`tag' (SD), interaction: failed reps = " e(N_misreps)       // [CHECK]

    *--- F.5.6 Table S7 (`tag'): 5 models --------------------------------------
    esttab current_use_`sfx' full_`sfx' users_`sfx' nonusers_`sfx' full_interact_`sfx' ///
        using "$dout/tableS7_std_`idx'_results.csv", replace plain             ///
        eform nobaselevels noomitted                                           ///
        cells(`"b(fmt(2) star) ci(fmt(2) par("(" "-" ")"))"')                  ///
        wide nonumbers                                                         ///
        mtitles("Current use" "Aligned: all" "Aligned: users" "Aligned: non-users" "Aligned: interaction") ///
        collabels("aPR" "95% CI")                                              ///
        order(`E' 1.current_fp 1.current_fp#c.`E' c.`E'#1.current_fp)          ///
        coeflabels(`E' "`lab'"                                                 ///
                   1.current_fp "Currently using FP"                           ///
                   1.current_fp#c.`E' "Empowerment x currently using"          ///
                   c.`E'#1.current_fp "Empowerment x currently using")         ///
        star(* 0.10 ** 0.05 *** 0.01)                                          ///
        stats(N, fmt(0) labels("N"))                                           ///
        note("Adjusted prevalence ratios per 1 SD increase in the `desc' (1 SD = `sd_`idx'_txt'' on the 0-1 scale), from modified Poisson regression (log link). Bootstrapped SEs (500 reps) clustered at facility level. Column 5: empowerment aPR refers to non-users; interaction term is the ratio of aPRs (users vs non-users).")

    *--- F.5.7 Interaction follow-up (figure + per-group effects) ---------------
    * [NOTE] at() is in SD units. Check min/max from F.5.0 and trim -2/+2 if
    *        the tails are sparse.
    estimates restore full_interact_`sfx'

    margins current_fp, at(`E' = (-2(.1)2))
    marginsplot, ///
        title("Predicted prevalence of aligned use (`desc', standardized)") ///
        xtitle("Empowerment (SD from mean)") ytitle("Pr(aligned use)")
    graph export "$dout/figS_interaction_margins_`idx'_sd.png", replace width(3000)

    margins, dydx(`E') at(current_fp = (0 1))                   // change in Pr per 1 SD
    lincom `E', irr                                              // aPR per 1 SD, non-users
    lincom `E' + 1.current_fp#c.`E', irr                         // aPR per 1 SD, users
}


/*==============================================================================
  END OF FILE
==============================================================================*/

