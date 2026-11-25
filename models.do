***************************************************************************************************************************************
//unique unique_id
//Number of unique values of unique_id is  414
//Number of records is  828 (visit-level; so per providers, it's doubble visits)

version 16
clear all
set more off
//ssc install estout
set seed 53943394

use "M:\개인자료\empowerment_analysis.dta", clear
 ** Model construction - misalignment 

global all_dims b_secondary b_economic b_lifecourse b_social_mobility b_social_expression b_social_collectivity b_social_action b_health_seeking
global all_dims5 b_secondary b_economic b_lifecourse b_social_total b_health_seeking

global controls_model1 LivingChildren_re i.wealth_quintile c.age i.CurrentlyMarried i.subcounty_id 
global controls_model2 LivingChildren_re i.wealth_quintile c.age i.CurrentlyMarried i.subcounty_id i.distance_close  


								 *******************************************************  
								 **** Analysis 1: misaligned use ~ empowerment (5 social empowerment dimensions as a 1 dimension) 
								 ******************************************************* 				
								 
// ** do not use this: ever contraceptive use 
// bootstrap, reps(500) cluster(facility_id): logit any_fpuse b_empowerment $controls_model1 if current_fp<. , or

//1. current contraceptive use 
bootstrap, reps(500) cluster(facility_id): logit current_fp b_empowerment_social_sum $controls_model1 if current_fp<. , or
estimates store current_use

//2. misaligned use (all users): using empowerment summing up social aspects 
bootstrap, reps(500) cluster(facility_id): logit aligned_use b_empowerment_social_sum $controls_model1 if current_fp<. , or
estimates store full_sumsocial

//3. misaligned use among current fp users : using empowerment summing up social aspects 
bootstrap, reps(500) cluster(facility_id): logit aligned_use b_empowerment_social_sum $controls_model1  if current_fp == 1, or
estimates store users_sumsocial

//4. misaligned use among current non-users: using empowerment summing up social aspects 
bootstrap, reps(500) cluster(facility_id): logit aligned_use b_empowerment_social_sum $controls_model1  if current_fp == 0 , or
estimates store nonusers_sumsocial

*Table 2 (regression results): empowmenrt - contraceptive use, misaglined use* 
esttab current_use full_sumsocial users_sumsocial nonusers_sumsocial using aligned_results.rtf, replace ///
    eform ///
	mtitle("All" "Full" "Users" "Non-users") ///
    cells("b(fmt(2) star) ci(fmt(2))") ///
    onecell   ///
    star(* 0.10 ** 0.05 *** 0.01) ///
    note("Bootstrapped SEs clustered at facility level")

//2=1. misaligned use (all users): using empowerment summing up social aspects 
bootstrap, reps(500) cluster(facility_id): logit aligned_use c.b_empowerment_social_sum##i.current_fp $controls_model1 if current_fp<. , or
estimates store full_sumsocial_interact

summarize b_empowerment_social_sum if current_fp<.   // check the range to pick sensible at() values

margins r.current_fp, at(b_empowerment_social_sum=(0(.1)1))
	
marginsplot, ///
    title("Predicted probability of misaligned use") ///
    xtitle("Empowerment (social) sum score") ///
    ytitle("Pr(misaligned use)") ///
    legend(order(1 "Not currently using FP" 2 "Currently using FP"))	
	
* simple slope of empowerment among current_fp == 1, from the pooled model
margins, dydx(b_empowerment_social_sum) at(current_fp=1)

* equivalently, via the raw coefficients:
lincom b_empowerment_social_sum + 1.current_fp#c.b_empowerment_social_sum
	
//misaligned use (all users, b_empowerment is weighting more to social empowerment aspects)
// bootstrap, reps(500) cluster(facility_id): logit misaligned_use b_empowerment $controls_model1 if current_fp<. , or
// estimates store full
 
// //misaligned use among current fp users 
// bootstrap, reps(500) cluster(facility_id): logistic misaligned_use b_empowerment $controls_model1  if current_fp == 1  
// estimates store users

// // model fits efficient without subcounty_id, so maybe removed this and put it as a sensitivity analysis 
// //5. misaligned use among current fp non-users 
// bootstrap, reps(500) cluster(facility_id): logit misaligned_use b_empowerment $controls_model1  if current_fp == 0 , or
// estimates store nonusers

// * Define the range of empowerment values
// summarize b_empowerment if current_fp == 0
// * Note the min and max to set your range
//
// * Predict probability across continuous values of b_empowerment
// margins, at(b_empowerment = (0(0.1)1)) vsquish
// * Adjust the range (0 to 1) and step (0.1) based on your variable's actual range
//
// * Plot the marginal predictions
// marginsplot, ///
//     recast(line) ///
//     recastci(rarea) ///
//     ciopt(color(%30)) ///
//     xtitle("Women's Empowerment Score") ///
//     ytitle("Predicted Probability of Misaligned Use") ///
//     title("Predicted Probability of Misaligned Use by Empowerment (Non-Users)")


// //5. category of misalignment use among current fp users with bootstrap 
// bootstrap, reps(500) cluster(facility_id) : mlogit cat_misaligned b_empowerment $controls_model1 if current_fp == 1, baseoutcome(1) rrr
// 
// //6. non-preferred use among current fp users : not related to preference (aligned/misaligned only related)
// bootstrap, reps(500) cluster(facility_id): logit nonpreferred_fpusers b_empowerment $controls_model1 if current_fp == 1 
// // 
// //7. binary cateory of preferred use among current fp users : not related to preference (aligned/misaligned only related) : COUNTERINTUITIVE!!!
// bootstrap, reps(500) cluster(facility_id): logit b_aligned_preferred b_empowerment $controls_model1 if current_fp == 1  
// 
// centile b_empowerment if current_fp == 1  , centile(10(10)90)
// return list
// local deciles "`r(c_1)' `r(c_2)' `r(c_3)' `r(c_4)' `r(c_5)' `r(c_6)' `r(c_7)' `r(c_8)' `r(c_9)' `r(c_10)'"
// display "`deciles'"
// local xlabel_option
// forvalues i = 1/9 {
//     local p = `i' * 10 // This creates the number for the label (10, 20, 30...)
//     local xlabel_option `"`xlabel_option' `=r(c_`i')' "`p'%" "'
// }
// margins, at(b_empowerment=(`deciles'))
// marginsplot, ytitle("Predicted Probability of haivng aligned preferred methods") ylabel(0.1(0.05)0.4) xlabel(`xlabel_option')

								 *******************************************************  
								 **** Analysis 2: quality ~ empowerment ****
								 ******************************************************* 	
** glm 
// capture program drop ame_glm
// program define ame_glm, eclass
//     glm b_quality b_empowerment_social_sum $controls_model2 ///
//         if current_fp == 1 & current_fp_type == 1, ///
//         family(binomial) link(logit)
//     margins, dydx(b_empowerment_social_sum) post
// end
//
// bootstrap, reps(500) cluster(facility_id): ame_glm
// estimates store quality_ame


capture program drop ame_frac
program define ame_frac, eclass
    fracreg logit b_quality b_empowerment_social_sum $controls_model2 ///
        if current_fp == 1 & current_fp_type == 1
    margins, dydx(*) post
end

bootstrap, reps(500) cluster(facility_id): ame_frac
estimates store quality_ame

* output
esttab quality_ame ///
    using "$dout/quality_ame_frac.rtf", replace ///
    cells("b(fmt(2) star) ci(fmt(2))") ///
    wide ///
    star(* 0.10 ** 0.05 *** 0.01) ///
    label title("Fractional logit: average marginal effects on quality of care") ///
    note("AMEs; bootstrapped CIs, 500 reps, clustered by facility_id")
//
// ///** outcome: number of supply available 
// bootstrap, reps(1000) cluster(facility_id):  reg b_facility_ready b_empowerment $controls_model2 if current_fp == 1 & current_fp_type== 1 
//			
// bootstrap, reps(1000) cluster(facility_id):  reg b_provider_quality_fp b_empowerment  $controls_model2 if current_fp == 1 & current_fp_type== 1 
// 
// bootstrap, reps(1000) cluster(facility_id):  reg b_provider_quality_mmi b_empowerment  $controls_model2 if current_fp == 1 & current_fp_type== 1 
//			
// bootstrap, reps(1000) cluster(facility_id):  reg b_provider_quality_respect b_empowerment  $controls_model2 if current_fp == 1 & current_fp_type== 1 
// 
// bootstrap, reps(1000) cluster(facility_id):  reg norm_provider_transparency b_empowerment  $controls_model2 if current_fp == 1 & current_fp_type== 1 
//
// centile b_empowerment if current_fp == 1 & current_fp_type== 1, centile(10(10)90)
// return list
// local deciles "`r(c_1)' `r(c_2)' `r(c_3)' `r(c_4)' `r(c_5)' `r(c_6)' `r(c_7)' `r(c_8)' `r(c_9)' `r(c_10)'"
// display "`deciles'"
// local xlabel_option
// forvalues i = 1/9 {
//     local p = `i' * 10 // This creates the number for the label (10, 20, 30...)
//     local xlabel_option `"`xlabel_option' `=r(c_`i')' "`p'%" "'
// }
// margins, at(b_empowerment=(`deciles'))
// marginsplot, ytitle("Predicted Probability of High Quality") ylabel(0.1(0.05)0.4) xlabel(`xlabel_option')

								 *******************************************************  
								 **** FORMATING DESCRIPTIVE TABLES *** 
								 ******************************************************* 	

* TABLE 1 (Descriptive)* 

table1 if aligned_use <., ///
vars(LivingChildren_re contn %2.1f \ wealth_quintile cat %2.1f \ age_cat cat \ CurrentlyMarried cat \ b_secondary bin \ b_employment bin \ b_paid_employment bin \ b_firstsex_age18above bin\  b_agecohab bin \ any_fpuse bin \ current_fp bin \ distance_close bin \ aligned_use bin \ b_empowerment contn %2.1f \qual_prov_mean contn %2.1f \b_quality contn %2.1f \current_fp_type cat \ subcounty_id cat) pdp(1) saving("$dout/table1.xlsx", replace)
					
					
* supplementary figure 1* 				
local GSZ   xsize(6) ysize(4.0)
local MARG  graphregion(margin(15 15 15 15)) plotregion(margin(5 5 5 5))
 				
graph bar b_empowerment if current_fp == 1  , over(current_fp_type )	ytitle ("Average empowerment score ")  bar(1, fcolor(navy) lcolor(navy)) ///
    legend(off) horizontal name(g_bytype, replace) title("A. facility type among FP users (n=1,315)", size(medium)  ) `GSZ' `MARG'    ///		
					
graph bar b_empowerment if current_fp == 1 & current_fp_type== 1 , over(facility_type_mc)	ytitle ("Average empowerment score ")  bar(1, fcolor(cranberry) lcolor(cranberry)) ///
    legend(off)	horizontal name(g_byfacility, replace)	title("B. facility level among current users seeking care at public facilities (n=879)", size(medium))   `GSZ' `MARG'   ///					
					
graph combine g_bytype g_byfacility, row(2) imargin(0 0 5 0) iscale(1)  
					
					
*supplementary figure 2 -- among current users* 	
** draw the rest in R. 
 
preserve 
export delimited using "$draw/empowerment_analysis_supp2.csv", replace 
restore 
 
** export dataset in R and graphing in R ** 
 
								 *******************************************************  
								 **** SENSITIVITY ANALYSIS ****
								 ******************************************************* 		

 
//using b_empowerment above 75 
* Step 1: Create empowerment quintiles
xtile emp_quintile = b_empowerment_social_sum if current_fp<., nquantiles(4)

* Check distribution
tabstat b_empowerment_social_sum, by(emp_quintile) stats(min max mean n)
 
* Step 3: Same for current FP use
bootstrap, reps(500) cluster(facility_id): ///
    logit current_fp ib1.emp_quintile $controls_model1 ///
    if current_fp<., or
estimates store emp_quint_curfp

* Step 4: Same for misaligned use among current users
bootstrap, reps(500) cluster(facility_id): ///
    logit aligned_use ib1.emp_quintile $controls_model1 ///
    if current_fp<., or
estimates store emp_quint_mis

* Step 4: Same for misaligned use among current users
bootstrap, reps(500) cluster(facility_id): ///
    logit aligned_use ib1.emp_quintile $controls_model1 ///
    if current_fp==1, or
estimates store emp_quint_mis_user

bootstrap, reps(500) cluster(facility_id): ///
    logit aligned_use ib1.emp_quintile $controls_model1 ///
    if current_fp==0, or
estimates store emp_quint_mis_nonuser


* Treat quintile as continuous to test linear trend
bootstrap, reps(500) cluster(facility_id): ///
    logit aligned_use c.emp_quintile $controls_model1 ///
    if current_fp<., or

*Table 2 (regression results): empowmenrt - contraceptive use, misaglined use* 
esttab emp_quint_curfp emp_quint_mis emp_quint_mis_user emp_quint_mis_nonuser using misaligned_results_quintile.rtf, replace ///
    eform ///
	mtitle("All" "Full" "Users" "Non-users") ///
    cells("b(fmt(2) star) ci(fmt(2))") ///
    onecell   ///
    star(* 0.10 ** 0.05 *** 0.01) ///
    note("Bootstrapped SEs clustered at facility level")

					
								 *******************************************************  
								 **** FIGURE 1: Combine 4 graphs with summary social dimensions  ****
								 ******************************************************* 		

								
capture program drop make_or_plotMAIN
program define make_or_plotMAIN
    syntax, MODEL(name) TITLE(string) SAVE(string) COLOR(string)

    matrix RT = r(table)

    preserve

    tempfile plotdata
    tempname H

    postfile `H' str40 varname str80 varlbl double y or lb ub p str40 label ///
        using `plotdata', replace

    local y = 5
    local ylabels

    foreach v in b_secondary b_economic b_lifecourse b_social_total b_health_seeking  {

        local col  = colnumb(RT, "`v'")
        local pval = RT[4, `col']
        local or_v = RT[1, `col']
        local lb_v = RT[5, `col']
        local ub_v = RT[6, `col']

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
		if "`v'" == "b_economic"             local orig_lbl "Economic"
		if "`v'" == "b_lifecourse"           local orig_lbl "Lifecourse"
		if "`v'" == "b_health_seeking"       local orig_lbl "Health seeking"
		if "`v'" == "b_social_total"     	 local orig_lbl `""Social (mobility/expression/" "collectivity/action)""'
		local ylabels `"`ylabels' `y' `"`orig_lbl'"'"'

        post `H' ("`v'") (`"`orig_lbl'"') (`y') (`or_v') (`lb_v') (`ub_v') ///
            (`pval') (`"`txt'"')

        local y = `y' - 1
    }

    postclose `H'
    use `plotdata', clear

	twoway ///
    (rcap lb ub y, horizontal lcolor(`color') lwidth(medthin)) ///
    (scatter y or, msymbol(circle) mcolor(`color')) ///
    (scatter y or, msymbol(none) ///
        mlabel(label) mlabposition(6) mlabgap(1.5) ///
        mlabsize(*0.8) mlabcolor(black)), ///
    xline(1, lcolor(gs10) lpattern(dash) lwidth(thin)) ///
    xscale(range(-1 6))  ///
    xlabel(0 1 2 3 4 5 6, format(%4.1f) labsize(vsmall)) ///
    ylabel(`ylabels', labsize(vsmall) angle(0)  ) ///  // <-- remove y axis line+ticks
    yscale(range(0.5 5.5) ) ///                               // <-- no y axis line
     ytitle("") xtitle("") legend(off) ///
    scheme(s1mono) ///
    graphregion(fcolor(white) lcolor(white) margin(l=25)) ///
    plotregion(fcolor(white) lcolor(white) style(none) margin(zero)) ///  // <-- removes frame
    xsize(6.5) ysize(4) ///
    title(`"`title'"', size(small) position(11)) ///
    saving(`"`save'"', replace)

    restore
end
								
													
set seed 12345
bootstrap, reps(500) cluster(facility_id) nodots: ///
    logit current_fp $all_dims5 $controls_model1 ///
    if current_fp <., or

estimates store decomp_curfp
make_or_plotMAIN, ///
    model(decomp_curfp) ///
    title("(A) Current FP use — all women") ///
    save("g1_curfpMain.gph") ///
	color(ebblue)
	
set seed 12345
bootstrap, reps(500) cluster(facility_id) nodots: ///
    logit aligned_use $all_dims5 $controls_model1 ///
    if current_fp <., or

estimates store decomp_simultaneous_full
make_or_plotMAIN, ///
    model(decomp_simultaneous_full) ///
    title("(B) aligned use — all women") ///
    save("g2_aligned_fullMain.gph")	 ///
	color(maroon)

set seed 12345
bootstrap, reps(500) cluster(facility_id) nodots: ///
    logit aligned_use $all_dims5 $controls_model1 ///
    if current_fp <. & current_fp == 1, or
estimates store decomp_simultaneous_user
make_or_plotMAIN, ///
    model(decomp_simultaneous_user) ///
    title("(C) aligned use — current FP users") ///
    save("g3_aligned_userMain.gph") ///
	color(orange)

set seed 12345
bootstrap, reps(500) cluster(facility_id) nodots: ///
    logit aligned_use $all_dims5 $controls_model1 ///
    if current_fp <. & current_fp == 0, or
estimates store decomp_simultaneous_nonuser

make_or_plotMAIN, ///
    model(decomp_simultaneous_nonuser) ///
    title("(D) aligned use — non-users") ///
    save("g4_aligned_nonuserMain.gph") ///
	color(emerald)



* Combine 4 graphs
graph combine ///
    "g1_curfpMain.gph" ///
    "g2_aligned_fullMain.gph" ///
    "g3_aligned_userMain.gph" ///
    "g4_aligned_nonuserMain.gph", ///
    rows(2) cols(2) ///
    graphregion(fcolor(white) lcolor(white)) ///
    imargin(tiny) ///
    xsize(10) ysize(8) scale(0.95)

graph save "$dout/combined_decomp_4modelsMain.gph", replace
graph export "$dout/combined_decomp_4modelsMain.png", replace width(3000)	


								 *******************************************************  
								 **** Sensitivity analysis : Combine 4 graphs, disaggregating further dimensions ****
								 ******************************************************* 		
capture program drop make_or_plot
program define make_or_plot
    syntax, MODEL(name) TITLE(string) SAVE(string) COLOR(string)

    matrix RT = r(table)

    preserve

    tempfile plotdata
    tempname H

    postfile `H' str40 varname str80 varlbl double y or lb ub p str40 label ///
        using `plotdata', replace

    local y = 8
    local ylabels

    foreach v in b_secondary b_economic b_lifecourse b_social_mobility ///
                 b_social_expression b_social_collectivity ///
                 b_social_action b_health_seeking {

        local col  = colnumb(RT, "`v'")
        local pval = RT[4, `col']
        local or_v = RT[1, `col']
        local lb_v = RT[5, `col']
        local ub_v = RT[6, `col']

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
		if "`v'" == "b_economic"             local orig_lbl "Economic"
		if "`v'" == "b_lifecourse"           local orig_lbl "Lifecourse"
		if "`v'" == "b_social_mobility"      local orig_lbl "Social mobility"
		if "`v'" == "b_social_expression"    local orig_lbl "Social expression"
		if "`v'" == "b_social_collectivity"  local orig_lbl "Social collectivity"
		if "`v'" == "b_social_action"        local orig_lbl "Social action"
		if "`v'" == "b_health_seeking"       local orig_lbl "Health seeking"
 
		local ylabels `"`ylabels' `y' `"`orig_lbl'"'"'

        post `H' ("`v'") (`"`orig_lbl'"') (`y') (`or_v') (`lb_v') (`ub_v') ///
            (`pval') (`"`txt'"')

        local y = `y' - 1
    }

    postclose `H'
    use `plotdata', clear

	twoway ///
    (rcap lb ub y, horizontal lcolor(`color') lwidth(medthin)) ///
    (scatter y or, msymbol(circle) mcolor(`color')) ///
    (scatter y or, msymbol(none) ///
        mlabel(label) mlabposition(6) mlabgap(1.5) ///
        mlabsize(*0.6) mlabcolor(black)), ///
    xline(1, lcolor(gs10) lpattern(dash) lwidth(thin)) ///
    xscale(range(-1 6))  ///
    xlabel(0 1 2 3 4 5 6, format(%4.1f) labsize(vsmall)) ///
     ylabel(`ylabels', labsize(vsmall) angle(0)  ) ///   
    yscale(range(0.5 9) ) ///                                
     ytitle("") xtitle("") legend(off) ///
    scheme(s1mono) ///
    graphregion(fcolor(white) lcolor(white) margin(l=25)) ///
    plotregion(fcolor(white) lcolor(white) style(none) margin(zero)) ///   
    xsize(6.5) ysize(4) ///
    title(`"`title'"', size(small) position(11)) ///
    saving(`"`save'"', replace)

    restore
end

set seed 12345
bootstrap, reps(500) cluster(facility_id) nodots: ///
    logit current_fp $all_dims $controls_model1 ///
    if current_fp <., or

estimates store decomp_curfp
make_or_plot, ///
    model(decomp_curfp) ///
    title("(A) Current FP use — all women") ///
    save("g1_curfp.gph") ///
	color(ebblue)
	
set seed 12345
bootstrap, reps(500) cluster(facility_id) nodots: ///
    logit aligned_use $all_dims $controls_model1 ///
    if current_fp <., or

estimates store decomp_simultaneous_full
make_or_plot, ///
    model(decomp_simultaneous_full) ///
    title("(B) aligned use — all women") ///
    save("g2_aligned_full.gph")	 ///
	color(maroon)

set seed 12345
bootstrap, reps(500) cluster(facility_id) nodots: ///
    logit aligned_use $all_dims $controls_model1 ///
    if current_fp <. & current_fp == 1, or
estimates store decomp_simultaneous_user
make_or_plot, ///
    model(decomp_simultaneous_user) ///
    title("(C) aligned use — current FP users") ///
    save("g3_aligned_user.gph") ///
	color(orange)

set seed 12345
bootstrap, reps(500) cluster(facility_id) nodots: ///
    logit aligned_use $all_dims $controls_model1 ///
    if current_fp <. & current_fp == 0, or
estimates store decomp_simultaneous_nonuser

make_or_plot, ///
    model(decomp_simultaneous_nonuser) ///
    title("(D) aligned use — non-users") ///
    save("g4_aligned_nonuser.gph") ///
	color(emerald)

* Combine 4 graphs (sensitivity)
graph combine ///
    "g1_curfp.gph" ///
    "g2_aligned_full.gph" ///
    "g3_aligned_user.gph" ///
    "g4_aligned_nonuser.gph", ///
    rows(2) cols(2) ///
    graphregion(fcolor(white) lcolor(white)) ///
    imargin(tiny) ///
    xsize(10) ysize(8) scale(0.95)

graph save "$dout/combined_decomp_4models.gph", replace
graph export "$dout/combined_decomp_4models.png", replace width(3000)	 
 
 
// // check the model efficiency  
// * Run model 1 (composite social index - 5 dims)
// logit misaligned_use $all_dims5 $controls_model1 if current_fp <.
// estimates store model5
//
// * Run model 2 (full sub-dimensions)
// logit misaligned_use $all_dims $controls_model1 if current_fp <.
// estimates store model_full
//
// * Compare AIC/BIC
// estat ic
// estimates stats model5 model_full 
 
 
								 *******************************************************  
								 **** HISTOGRAM : Empowerment and quality scores ****
								 *******************************************************
* Histogram: empowerment score
histogram b_empowerment_social_sum, ///
    percent ///
    fcolor(maroon%80) lcolor(maroon%50) lwidth(thin) ///
    title("") ///
    xtitle("Empowerment score", size(small)) ///
    ytitle("Percent (%)", size(small)) ///
    xlabel(, labsize(vsmall)) ///
    ylabel(, labsize(vsmall)) ///
    subtitle("(A) Distribution of empowerment score", ///
             size(vsmall) position(11)) ///
    graphregion(fcolor(white) lcolor(white) ifcolor(white) ilcolor(white)) ///
    plotregion(fcolor(white) lcolor(white)) ///
    scheme(s1mono) ///
    saving("hist_empowerment.gph", replace) 
 
histogram b_quality, ///
    percent ///
    fcolor(navy%80) lcolor(navy%50) lwidth(thin) ///
    title("") ///
    xtitle("Quality score", size(small)) ///
    ytitle("Percent (%)", size(small)) ///
    xlabel(, labsize(vsmall)) ///
    ylabel(, labsize(vsmall)) ///
    subtitle("(B) Distribution of quality score", ///
             size(vsmall) position(11)) ///
    graphregion(fcolor(white) lcolor(white) ifcolor(white) ilcolor(white)) ///
    plotregion(fcolor(white) lcolor(white)) ///
    scheme(s1mono) ///
    saving("hist_quality.gph", replace)
 
* Combine
graph combine ///
    "hist_empowerment.gph" ///
    "hist_quality.gph", ///
    rows(2) cols(1) ///
    scale(0.9) ///
    graphregion(fcolor(white) lcolor(white) ifcolor(white) ilcolor(white)) ///
    xsize(6) ysize(8) ///
    name(hist_combined, replace)

graph export "$dout/hist_combined.png", replace width(3200)


								 *******************************************************  
								 **** alternative construction of quality following Sudhinaraset et al 2018) ****
								 *******************************************************

*** alterantive construction of quality of care and run regression **b_total_score_equalwgt** 
bootstrap, reps(500) cluster(facility_id): ///
    glm b_total_score_equalwgt b_empowerment $controls_model2 ///
    if current_fp == 1 & current_fp_type == 1, ///
    family(binomial) link(logit)
estimates store alterquality_glm
 
*Table S4 (regression results): empowmenrt - quality wihtin public fac, 
esttab alterquality_glm   ///
    using "$dout/quality_results_alternative.rtf", replace ///
    eform ///
    mtitles("Quality score"  ) ///
    cells("b(fmt(2)star) ci(fmt(2))") ///
    collabels("OR" "95% CI") ///
    star(* 0.10 ** 0.05 *** 0.01) ///  
    note("Coefficients presented as odds ratios (OR) with 95% confidence intervals." ///
         "Bootstrapped standard errors clustered at facility level (137 clusters)." ///
         "* p<0.10, ** p<0.05, *** p<0.01")

								 *******************************************************  
								 **** summary table for quality indicators ****
								 *******************************************************	 
preserve 

gen varname = ""
gen n = .
gen mean = .
gen sd = .
gen min = .
gen max = .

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
    quietly summarize `v'
    replace varname = "`v'"  in `i'
    replace n    = r(N)      in `i'
    replace mean = r(mean)   in `i'
    replace sd   = r(sd)     in `i'
    replace min  = r(min)    in `i'
    replace max  = r(max)    in `i'
    local i = `i' + 1
}

* keep only filled rows
keep if varname != ""
keep varname n mean sd min max

* export to excel
export excel using "$dout/tabstat_results.xlsx", firstrow(variables) replace

restore

								 *******************************************************  
								 **** ssummary table for empowerment score items.   ****
								 *******************************************************	
preserve
 
* summarize and store results in a dataset
gen varname = ""
gen n = .
gen mean = .
gen sd = .
gen min = .
gen max = .

local vars b_secondary b_firstsex_age18above b_agecohab b_employment b_paid_employment  ///
			s12_23womgrp_re s12_24help_re s12_25improve_re /// social participation and collective action 
			b_s12_9family_re b_s12_10want_re b_s12_11hhduties_re /// mobility for social participation 
			b_s12_12express_re b_s12_13notagree_re b_s12_14most_re b_s12_15fairly_re b_s12_16consider_re /// social expression 
			b_s12_19wellbeing_re b_s12_20treated_re b_s12_21obtain_re b_s12_22health_re /// collective efficacy 
			b_s12_17women_re b_s12_18entitlements_re b_religion_fp_noimpact /// access to healthcare 

local i = 1
foreach v of local vars {
    quietly summarize `v' if current_fp < .
    replace varname = "`v'"  in `i'
    replace n    = r(N)      in `i'
    replace mean = r(mean)   in `i'
    replace sd   = r(sd)     in `i'
    replace min  = r(min)    in `i'
    replace max  = r(max)    in `i'
    local i = `i' + 1
}

* keep only filled rows
keep if varname != ""
keep varname n mean sd min max

* export to excel
export excel using "$dout/tabstat_empowerment_results.xlsx", firstrow(variables) replace

restore


								 *******************************************************  
								 **** summary table for quality following Sudhinaraset et al 2018)   ****
								 *******************************************************
preserve
 
* summarize and store results in a dataset
gen varname = ""
gen n = .
gen mean = .
gen sd = .
gen min = .
gen max = .

local vars q_elec q_water q_enough q_confiden q_hygiene q_safety q_timespent ///
			q_intro q_byname q_respect ///
			q_friendly q_care q_feeling q_questions q_attention q_bestcare q_trust q_decision q_language   ///
           b_total_score_20 b_autonomy_score b_climate_score b_total_score_equalwgt

  
local i = 1
foreach v of local vars {
    quietly summarize `v' if current_fp<. &  current_fp_type== 1 
    replace varname = "`v'"  in `i'
    replace n    = r(N)      in `i'
    replace mean = r(mean)   in `i'
    replace sd   = r(sd)     in `i'
    replace min  = r(min)    in `i'
    replace max  = r(max)    in `i'
    local i = `i' + 1
}

* keep only filled rows
keep if varname != ""
keep varname n mean sd min max

* export to excel
export excel using "$dout/tabstat_quality_sensitivity.xlsx", firstrow(variables) replace

restore

								 *******************************************************  
								 **** sensitivity: misaligned use ~ alternative empowerment 4 dimension  
								 ******************************************************* 				
								 
// ** do not use this: ever contraceptive use 
// bootstrap, reps(500) cluster(facility_id): logit any_fpuse b_empowerment $controls_model1 if current_fp<. , or

//1. current contraceptive use 
bootstrap, reps(500) cluster(facility_id): logit current_fp b_empowerment_alter $controls_model1 if current_fp<. , or
estimates store current_use_alter

//2. misaligned use (all users): using empowerment summing up social aspects 
bootstrap, reps(500) cluster(facility_id): logit aligned_use b_empowerment_alter $controls_model1 if current_fp<. , or
estimates store full_sumsocial_alter

//3. misaligned use among current fp users : using empowerment summing up social aspects 
bootstrap, reps(500) cluster(facility_id): logit aligned_use b_empowerment_alter $controls_model1  if current_fp == 1, or
estimates store users_sumsocial_alter

//4. misaligned use among current non-users: using empowerment summing up social aspects 
bootstrap, reps(500) cluster(facility_id): logit aligned_use b_empowerment_alter $controls_model1  if current_fp == 0 , or
estimates store nonusers_sumsocial_alter


*Table 2 (regression results): empowmenrt - contraceptive use, misaglined use* 
esttab current_use_alter full_sumsocial_alter users_sumsocial_alter nonusers_sumsocial_alter using misaligned_sensitivity_results.rtf, replace ///
    eform ///
	mtitle("All" "Full" "Users" "Non-users") ///
    cells("b(fmt(2) star) ci(fmt(2))") ///
    onecell   ///
    star(* 0.10 ** 0.05 *** 0.01) ///
    note("Bootstrapped SEs clustered at facility level. Alternative empowerment measure without lifecourse and religion factor")

