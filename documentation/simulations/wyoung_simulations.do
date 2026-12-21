*********************************************************************************************************************
*********************************************************************************************************************
* This script provides companion code for the -wyoung- Stata command. See https://reifjulian.github.io/wyoung/documentation/wyoung.pdf for additional details.

* Citation:
* Jones, D., D. Molitor, and J. Reif. "What Do Workplace Wellness Programs Do? Evidence from the Illinois Workplace Wellness Study." Quarterly Journal of Economics, November 2019, 134(4): 1747-1791.


*********************************************************************************************************************
*********************************************************************************************************************
*********************************************************************************************************************
* This script runs simulations to test the family-wise error rate (and power) of the Westfall-Young resampling method
* NSIM specifies how many simulations to run for each particular example
* NBOOT specifies the number of bootstraps employed by the Westfall-Young command for each particular simulation
* NOBS specifies the sample size
* Ideally, both NSIM and NBOOT are "large". However, if forced to choose for computational reasons, Westfall and Young (1993) recommend erring on the side of using NSIM > NBOOT. 

* The simulations are split into batches that are run in parallel, as separate Stata jobs, using the -dobatch- command. Each batch is run by wyoung_simulations_batch.do
* NBATCH specifies how many batches each scenario is split into. The total number of Stata jobs is NBATCH X (number of scenarios)
* MAXJOBS specifies how many Stata jobs are allowed to run at the same time. Set this according to the number of processors on your machine

* Note: this script requires the -texsave- and -dobatch- modules to run. To install them, type the following at the Stata prompt:
*   ssc install texsave, replace
*   net install dobatch, from("https://raw.githubusercontent.com/reifjulian/dobatch/master") replace
*********************************************************************************************************************
*********************************************************************************************************************
*********************************************************************************************************************
clear
adopath ++ "../../src"
version 18
set more off
program drop _all
tempfile results t

* Simulation intermediate results are outputted here
local outdir "output"
cap mkdir "`outdir'"
cap mkdir "`outdir'/batches"

* Table is outputted here
local tbldir "tables"
cap mkdir "`tbldir'"

* Initialize log
cap mkdir "`outdir'/logs"
cap log close
local datetime : di %tcCCYY.NN.DD!-HH.MM.SS `=clock("$S_DATE $S_TIME", "DMYhms")'
log using "`outdir'/logs/`datetime'.log.txt", text

local NSIM  = 2000
local NBOOT = 1000
local NOBS  = 100

local NBATCH  = 20
local MAXJOBS = 220

local scenarios "normal subgroup lognormal correlated cluster lincom nlcom multiplefamilyp permute permutestrata permutecluster"

***********************************
* Run simulations for each scenario, in parallel
***********************************

* Each Stata job uses one processor. These settings can be overridden by defining the globals before running this script; see -help dobatch-
if mi("$DOBATCH_MAX_STATA_JOBS")     global DOBATCH_MAX_STATA_JOBS = `MAXJOBS'
if mi("$DOBATCH_MIN_CPUS_AVAILABLE") global DOBATCH_MIN_CPUS_AVAILABLE = 1

* Record the start time
local start_time = clock(c(current_date) + " " + c(current_time), "DMY hms")
di "Start date and time: $S_DATE $S_TIME"

* Simulations first, ..., last are assigned to each batch
* Note: each batch sets its own seed and random-number stream (see wyoung_simulations_batch.do). The results are therefore reproducible,
* and do not depend on the order in which the batches are run or on which scenarios are included. They do depend on NSIM and NBATCH
local batchsize = ceil(`NSIM'/`NBATCH')

foreach scen of local scenarios {
	forval first = 1(`batchsize')`NSIM' {
		local last = min(`first'+`batchsize'-1, `NSIM')
		cap erase "`outdir'/batches/simulation_`scen'_`first'_`last'.dta"
		dobatch wyoung_simulations_batch.do `scen' `first' `last' `NBOOT' `NOBS'
	}
}

* Wait until all the batches have finished
dobatch_wait

* Report the runtime of the simulations. Note: -dobatch_wait- checks for finished jobs at intervals (5 minutes by default), so the runtime is rounded up to that interval.
di "End date and time: $S_DATE $S_TIME"
local runtime = (clock(c(current_date) + " " + c(current_time), "DMY hms") - `start_time') / 1000 / 3600
di as text "Runtime (hours): " as result %6.2f `runtime'

* Combine the batches for each scenario
foreach scen of local scenarios {
	
	clear
	forval first = 1(`batchsize')`NSIM' {
		local last = min(`first'+`batchsize'-1, `NSIM')
		cap confirm file "`outdir'/batches/simulation_`scen'_`first'_`last'.dta"
		if _rc {
			di as error "Results are missing for simulations `first'-`last' of scenario `scen'. See the log file `outdir'/logs/simulation_`scen'_`first'_`last'.log"
			exit 601
		}
		append using "`outdir'/batches/simulation_`scen'_`first'_`last'.dta"
	}
	
	* Require every simulation, specification and hypothesis exactly once
	local K = cond("`scen'"=="multiplefamilyp",20,10)
	local specs = cond("`scen'"=="cluster",3,1)
	assert _N==`NSIM'*`specs'*`K'
	assert inrange(sim,1,`NSIM') & sim==int(sim)
	assert inrange(k,1,`K') & k==int(k)
	if "`scen'"=="cluster" {
		assert inlist(vce+"_"+bootstrap,"iid_standard","cluster_standard","cluster_cluster")
		isid sim vce bootstrap k
	}
	else isid sim k

	* Check the requested settings and the number of draws accounted for by each method
	assert NOBS==`NOBS' & NBOOT==`NBOOT'
	assert inrange(N_reps,1,NBOOT) & N_misreps>=0 & N_reps+N_misreps==NBOOT
	if inlist("`scen'","permute","permutestrata","permutecluster") {
		assert inrange(N_reps_permute,1,NBOOT) & N_misreps_permute>=0 & N_reps_permute+N_misreps_permute==NBOOT
	}
	
	gen NSIM = `NSIM'
	order NSIM, after(NOBS)
	sort sim k, stable
	compress
	save "`outdir'/simulation_`scen'.dta", replace
}


* Settings formatted for the table notes
local NSIM_txt  = strtrim("`: di %12.0fc `NSIM''")
local NBOOT_txt = strtrim("`: di %12.0fc `NBOOT''")
local NOBS_txt  = strtrim("`: di %12.0fc `NOBS''")
local total_txt = strtrim("`: di %12.0fc 10*`NOBS''")

* Calculate family-wise rejection proportions for all four tables
program define _wyoung_rates
	syntax varlist, nsim(integer)

	foreach v of local varlist {
		assert inrange(`v',0,1)
		gen double `v'_05 = `v'<.05
	}
	* Count simulations with at least one rejection in the family
	collapse (max) *_05, by(sim scenario) fast
	bysort scenario (sim): assert _N==`nsim' & sim==_n
	collapse (sum) *_05, by(scenario) fast

	* Round counts to the nearest thousandth of the simulations, with ties rounded up
	foreach v of varlist *_05 {
		replace `v' = floor(1000*`v'/`nsim' + .5)/1000
	}
	list
end

***********************************
* Calculate family-wise error rates for Table 1
***********************************


use "`outdir'/simulation_normal.dta", clear
gen scenario = "normal"

append using "`outdir'/simulation_lognormal.dta"
replace scenario = "lognormal" if mi(scenario)

append using "`outdir'/simulation_correlated.dta"
replace scenario = "simulation_correlated" if mi(scenario)

append using "`outdir'/simulation_subgroup.dta"
replace scenario = "subgroup" if mi(scenario)

_wyoung_rates p pwyoung psidak pbonf, nsim(`NSIM')

***
* Format and output LaTeX
***
gen dummy=1
preserve
	foreach v in pwyoung_05 psidak_05 pbonf_05 p_05 {
		keep `v' dummy scenario
		reshape wide `v', i(dummy) j(scenario) str
		rename `v'* *
		gen var = "`v'"
		if "`v'"!="pwyoung_05" append using "`t'"
		save "`t'", replace
		restore, preserve
	}
restore, not

use "`t'", clear
drop dummy
order var normal subgroup simulation_correlated lognormal 

replace var = "Unadjusted"      if var=="p_05"
replace var = "Bonferroni-Holm" if var=="pbonf_05"
replace var = "Sidak-Holm"      if var=="psidak_05"
replace var = "Westfall-Young"  if var=="pwyoung_05"

set obs `=_N+3'
replace var = "Num. observations"   if _n==_N-2
replace var = "Num. hypotheses"     if _n==_N-1
replace var = "Hypotheses are true" if _n==_N

foreach v of varlist normal-lognormal {
	replace `v' = 10  if var=="Num. hypotheses"
	replace `v' = `NOBS' if var=="Num. observations"
	
	tostring `v', replace force format(%12.3fc)
	replace `v' = subinstr(`v',".000","",1) if inlist(var,"Num. observations","Num. hypotheses")
	
	if "`v'"!="simulation_correlated" replace `v' = "Y" if var=="Hypotheses are true"
	else                              replace `v' = "N" if var=="Hypotheses are true"
}

label var var "Adjustment method"
label var normal "Normal errors"
label var subgroup "Multiple subgroups"
label var lognormal "Lognormal errors"
label var simulation_correlated "Correlated errors"

local fn "Notes: The table reports the proportion of `NSIM_txt' simulations with at least one rejection using the strict rule \(p < 0.05\). In columns (1), (2), and (4), all null hypotheses are true, so the proportions estimate the family-wise error rate at a nominal level of 0.05. In column (3), all null hypotheses are false, so the proportion estimates the power to detect at least one effect. Column (2) uses `NOBS_txt' observations per regression and `total_txt' observations in total. The Westfall-Young adjustment is applied using `NBOOT_txt' bootstraps."
texsave using "`tbldir'/wyoung1.tex", hlines(-3) autonumber nofix marker("tab:wyoung1") title("Family-wise rejection proportions at \(\alpha = 0.05\)") footnote("`fn'") varlabels replace


***********************************
* Calculate family-wise error rates for Table 2 (clustering)
***********************************

use "`outdir'/simulation_cluster.dta", clear
gen scenario = "v_" + vce + "_b_" + bootstrap

_wyoung_rates p pwyoung psidak pbonf, nsim(`NSIM')

***
* Format and output Table 2
***
gen dummy=1
preserve
	foreach v in pwyoung_05 psidak_05 pbonf_05 p_05 {
		keep `v' dummy scenario
		reshape wide `v', i(dummy) j(scenario) str
		rename `v'* *
		gen var = "`v'"
		if "`v'"!="pwyoung_05" append using "`t'"
		save "`t'", replace
		restore, preserve
	}
restore, not

use "`t'", clear
drop dummy
order var v_iid_b_standard v_cluster_b_standard v_cluster_b_cluster 

replace var = "Unadjusted"      if var=="p_05"
replace var = "Bonferroni-Holm" if var=="pbonf_05"
replace var = "Sidak-Holm"      if var=="psidak_05"
replace var = "Westfall-Young"  if var=="pwyoung_05"

set obs `=_N+4'
replace var = "Num. observations"  if _n==_N-3
replace var = "Num. hypotheses"    if _n==_N-2
replace var = "Model std. errors"  if _n==_N-1
replace var = "Cluster bootstrap"  if _n==_N

foreach v of varlist v_* {
	replace `v' = 10   if var=="Num. hypotheses"
	replace `v' = 10*`NOBS' if var=="Num. observations"
	
	tostring `v', replace force format(%12.3fc)
	replace `v' = subinstr(`v',".000","",1) if inlist(var,"Num. observations","Num. hypotheses")
	
	if inlist("`v'","v_iid_b_standard")                           replace `v' = "Homoskedastic" if var=="Model std. errors"
	if inlist("`v'","v_cluster_b_standard","v_cluster_b_cluster") replace `v' = "Clustered" if var=="Model std. errors"
	
	if "`v'"=="v_cluster_b_cluster" replace `v' = "Y" if var=="Cluster bootstrap"
	else                            replace `v' = "N" if var=="Cluster bootstrap"
}

label var var "Adjustment method"
label var v_iid_b_standard "(1)"
label var v_cluster_b_standard "(2)"
label var v_cluster_b_cluster "(3)"

local fn "Notes: The table reports the proportion of `NSIM_txt' simulations with at least one rejection using the strict rule \(p < 0.05\). The difference between columns (1) and (2) is the assumption about the standard errors (homoskedastic or clustered). The difference between columns (2) and (3) is the method of bootstrapping (resampling over individual observations versus clusters), which matters only for the Westfall-Young adjustment. All null hypotheses are true, so the proportions estimate the family-wise error rate at a nominal level of 0.05. Each simulation generated `NOBS_txt' panels (clusters) with 10 time periods. The Westfall-Young adjustment is applied using `NBOOT_txt' bootstraps."
texsave using "`tbldir'/wyoung2.tex", hlines(-4) nofix marker("tab:wyoung2") title("Family-wise rejection proportions at \(\alpha = 0.05\), when the data generating process is serially correlated") footnote("`fn'") varlabels replace

***********************************
* Calculate family-wise error rates for Table 3 (combination of restrictions)
***********************************
use "`outdir'/simulation_multiplefamilyp.dta", clear
gen scenario = "multiplefamilyp"
append using "`outdir'/simulation_lincom.dta"
append using "`outdir'/simulation_nlcom.dta"



_wyoung_rates p pwyoung psidak pbonf, nsim(`NSIM')

***
* Format and output LaTeX
***
gen dummy=1
preserve
	foreach v in pwyoung_05 psidak_05 pbonf_05 p_05 {
		keep `v' dummy scenario
		reshape wide `v', i(dummy) j(scenario) str
		rename `v'* *
		gen var = "`v'"
		if "`v'"!="pwyoung_05" append using "`t'"
		save "`t'", replace
		restore, preserve
	}
restore, not

use "`t'", clear
drop dummy
order var multiplefamilyp linear nonlinear

replace var = "Unadjusted"      if var=="p_05"
replace var = "Bonferroni-Holm" if var=="pbonf_05"
replace var = "Sidak-Holm"      if var=="psidak_05"
replace var = "Westfall-Young"  if var=="pwyoung_05"

set obs `=_N+2'
replace var = "Num. observations"   if _n==_N-1
replace var = "Num. hypotheses"     if _n==_N

foreach v of varlist multiplefamilyp linear nonlinear {
	replace `v' = 10  if var=="Num. hypotheses" & inlist("`v'","linear","nonlinear")
	replace `v' = 20  if var=="Num. hypotheses" & inlist("`v'","multiplefamilyp")
	replace `v' = `NOBS' if var=="Num. observations"
	
	tostring `v', replace force format(%12.3fc)
	replace `v' = subinstr(`v',".000","",1) if inlist(var,"Num. observations","Num. hypotheses")
}

label var var "Adjustment method"
label var linear "Linear restriction"
label var nonlinear "Nonlinear restriction"
label var multiplefamilyp "Multiple regressors"

local fn "Notes: The table reports the proportion of `NSIM_txt' simulations with at least one rejection using the strict rule \(p < 0.05\). All null hypotheses are true, so the proportions estimate the family-wise error rate at a nominal level of 0.05. Section \ref{SS-multiple regressors} describes the data-generating process used in column (1). Section \ref{SS-combination} describes the data-generating process used in columns (2) and (3). The Westfall-Young adjustment is applied using `NBOOT_txt' bootstraps."
texsave using "`tbldir'/wyoung3.tex", hlines(-2) autonumber nofix marker("tab:wyoung3") title("Family-wise rejection proportions at \(\alpha = 0.05\), when testing hypotheses with multiple regressors or restrictions") footnote("`fn'") varlabels replace


***********************************
* Table 4 (permutation)
***********************************
use "`outdir'/simulation_permute.dta", clear
gen scenario = "permute"
append using "`outdir'/simulation_permutestrata.dta"
replace scenario = "strata" if mi(scenario)
append using "`outdir'/simulation_permutecluster.dta"
replace scenario = "cluster" if mi(scenario)

_wyoung_rates p pwyoung pwyoung_permute psidak pbonf, nsim(`NSIM')

***
* Format and output LaTeX
***

gen dummy=1
preserve
	foreach v in pwyoung_permute_05 pwyoung_05 psidak_05 pbonf_05 p_05 {
		keep `v' dummy scenario
		reshape wide `v', i(dummy) j(scenario) str
		rename `v'* *
		gen var = "`v'"
		if "`v'"!="pwyoung_permute_05" append using "`t'"
		save "`t'", replace
		restore, preserve
	}
restore, not

use "`t'", clear
drop dummy
order var permute strata cluster

replace var = "Unadjusted"      if var=="p_05"
replace var = "Bonferroni-Holm" if var=="pbonf_05"
replace var = "Sidak-Holm"      if var=="psidak_05"
replace var = "Westfall-Young (bootstrap)"  if var=="pwyoung_05"
replace var = "Westfall-Young (permutation)"  if var=="pwyoung_permute_05"

set obs `=_N+2'
replace var = "Num. observations"   if _n==_N-1
replace var = "Num. hypotheses"     if _n==_N

foreach v of varlist permute strata cluster {
	replace `v' = 10  if var=="Num. hypotheses"
	replace `v' = `NOBS' if var=="Num. observations" & inlist("`v'","permute","strata")
	replace `v' = 10*`NOBS' if var=="Num. observations" & inlist("`v'","cluster")
	
	tostring `v', replace force format(%12.3fc)
	replace `v' = subinstr(`v',".000","",1) if inlist(var,"Num. observations","Num. hypotheses")

	replace `v' = "" if `v'=="."
}

label var var "Adjustment method"
label var permute "Individual"
label var strata "Stratified"
label var cluster "Clustered"

local fn "Notes: The table reports the proportion of `NSIM_txt' simulations with at least one rejection using the strict rule \(p < 0.05\). All null hypotheses are true, so the proportions estimate the family-wise error rate at a nominal level of 0.05. In column (1), individuals are randomly assigned to treatment with a probability of 0.5. In column (2), treatment is randomly assigned to half of each of 10 strata, rounding down for odd stratum sizes. In column (3), treatment is assigned at the cluster level, with `NOBS_txt' clusters of 10 observations each. The Westfall-Young adjustments are applied using `NBOOT_txt' bootstraps/permutations."
local headerlines `"headerlines2("& \multicolumn{3}{c}{Method of random assignment} \tabularnewline" "\cmidrule{2-4}")"'
texsave using "`tbldir'/wyoung4.tex", hlines(-2) autonumber nofix marker("tab:wyoung4") title("Family-wise rejection proportions at \(\alpha = 0.05\), when treatment is randomized") footnote("`fn'") varlabels `headerlines' replace

cap log close

** EOF
