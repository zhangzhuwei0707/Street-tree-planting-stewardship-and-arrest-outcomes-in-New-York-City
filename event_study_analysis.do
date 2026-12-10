ssc install sum2docx, replace
ssc install asdoc, replace
ssc install ftools, replace
ssc install require, replace
ssc install reghdfe, replace
ssc install coefplot, replace
ssc install outreg2, replace
ssc install ppmlhdfe, replace
ssc install coefplot, replace

* Event-study analysis

* Declare the panel data structure
xtset objectid_1 years

* Convert event time to a numeric variable
destring lagged_year, gen(rel_time) ignore("NA")

* Group event times at or beyond -5 and +5 into the endpoint categories
replace rel_time = -5 if rel_time < -5
replace rel_time = 5 if rel_time > 5

* Generate event-time indicators interacted with treatment status
forvalues i = 5(-1)1{
	gen pre_`i' = (rel_time == -`i' & treated == 1)
}

gen current = (rel_time == 0 & treated == 1)

forvalues j = 1(1)5{
	gen post_`j' = (rel_time == `j' & treated == 1)
}

* Use the year before planting (event time -1) as the reference period
drop pre_1

* Estimate fixed-effects event-study models for total, violent, and property arrests
xtreg allcrime_count white_value owner_value vacancy_value pre_* current post_* i.years, fe vce(cluster objectid_1) level(99)

xtreg violent_count white_value owner_value vacancy_value pre_* current post_* i.years, fe vce(cluster objectid_1) level(99)
	
xtreg property_count white_value owner_value vacancy_value pre_* current post_* i.years, fe vce(cluster objectid_1) level(99)

* Plot event-study coefficients and 99% confidence intervals for property arrests
coefplot, vertical keep(pre_* current post_*) ///
    order(pre_5 pre_4 pre_3 pre_2 current post_1 post_2 post_3 post_4 post_5) ///
    level(99) ///
    xline(5, lwidth(vthin) lpattern(dash) lcolor(gray)) ///
    yline(0, lcolor(gray*0.8)) ///
    ciopts(lcolor(dknavy) lpattern(dash) recast(rcap) msize(medium)) ///
    msymbol(circle_hollow) mcolor(red*1.5) ///
    scheme(s1mono) ///
    ylabel(, labsize(*1.2)) ///
    xtitle(" " "Years Relative to Planting", size(medium)) ///
    ytitle("Event-Study Coefficient Estimates", size(medium)) ///
    addplot(line @b @at, lcolor(red*1.5) lpattern(solid) lwidth(medium))




