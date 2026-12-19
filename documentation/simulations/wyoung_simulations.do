*********************************************************************************************************************
*********************************************************************************************************************
* This script provides companion code for the -wyoung- Stata command. See www.nber.org/workplacewellness/s/wyoung.pdf for additional details.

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
	
	* Confirm that all simulations are present
	qui tab sim
	assert r(r)==`NSIM'
	
	gen NSIM = `NSIM'
	order NSIM, after(NOBS)
	sort sim k, stable
	compress
	save "`outdir'/simulation_`scen'.dta", replace
}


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

* Flag hypotheses that are rejected at alpha = 0.05
foreach v in p pwyoung psidak pbonf {
	assert inrange(`v',0,1)
	gen `v'_05 = `v'<.05
}

* Family-wise error rate: probability of rejecting 1 (or more) hypotheses out of this family of 10 hypotheses
collapse (max) *_*, by(sim scenario) fast

* Calculate what proportion of the time this happens
collapse (mean) *_*, by(scenario) fast
list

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
replace var = "Bonferroni"      if var=="pbonf1_05"
replace var = "Bonferroni-Holm" if var=="pbonf_05"
replace var = "Sidak-Holm"      if var=="psidak_05"
replace var = "Westfall-Young"  if var=="pwyoung_05"

set obs `=_N+3'
replace var = "Num. observations"   if _n==_N-2
replace var = "Num. hypotheses"     if _n==_N-1
replace var = "Hypotheses are true" if _n==_N

foreach v of varlist normal-lognormal {
	replace `v' = 10  if var=="Num. hypotheses"
	replace `v' = 100 if var=="Num. observations"
	
	tostring `v', replace force format(%12.3fc)
	replace `v' = subinstr(`v',".000","",1)
	
	if "`v'"!="simulation_correlated" replace `v' = "Y" if var=="Hypotheses are true"
	else                              replace `v' = "N" if var=="Hypotheses are true"
}

label var var "Adjustment method"
label var normal "Normal errors"
label var subgroup "Multiple subgroups"
label var lognormal "Lognormal errors"
label var simulation_correlated "Correlated errors"

local fn "Notes: Table reports the proportion of 2,000 simulations where at least one null hypothesis in a family of 10 hypotheses was rejected. In the simulations reported in columns (1), (2), and (4), all hypotheses are true, so lower rejection rates indicate better performance. In contrast, for the simulation reported in column (3), all hypotheses are false, so higher rejection rates indicate better performance. The Westfall-Young adjustment is applied using 1,000 bootstraps."
texsave using "`tbldir'/wyoung1.tex", hlines(-3) autonumber nofix marker("tab:wyoung1") title("Family-wise rejection proportions at \(\alpha = 0.05\)") footnote("`fn'") varlabels replace


***********************************
* Calculate family-wise error rates for Table 2 (clustering)
***********************************

use "`outdir'/simulation_cluster.dta", clear
gen scenario = "v_" + vce + "_b_" + bootstrap

* Flag hypotheses that are rejected at alpha = 0.05
foreach v in p pwyoung psidak pbonf {
	assert inrange(`v',0,1)
	gen `v'_05 = `v'<.05
}

* Family-wise error rate: probability of rejecting 1 (or more) hypotheses out of this family of 10 hypotheses
collapse (max) *_*, by(sim scenario) fast

* Calculate what proportion of the time this happens
collapse (mean) *_*, by(scenario) fast
list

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
replace var = "Bonferroni"      if var=="pbonf1_05"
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
	replace `v' = 1000 if var=="Num. observations"
	
	tostring `v', replace force format(%12.3fc)
	replace `v' = subinstr(`v',".000","",1)
	
	if inlist("`v'","v_iid_b_standard")                           replace `v' = "Homoskedastic" if var=="Model std. errors"
	if inlist("`v'","v_cluster_b_standard","v_cluster_b_cluster") replace `v' = "Clustered" if var=="Model std. errors"
	
	if "`v'"=="v_cluster_b_cluster" replace `v' = "Y" if var=="Cluster bootstrap"
	else                            replace `v' = "N" if var=="Cluster bootstrap"
}

label var var "Adjustment method"
label var v_iid_b_standard "(1)"
label var v_cluster_b_standard "(2)"
label var v_cluster_b_cluster "(3)"

local fn "Notes: Table reports the proportion of 2,000 simulations where at least one null hypothesis in a family of 10 hypotheses was rejected. The difference between columns (1) and (2) is the assumption about the standard errors (homoskedastic or clustered). The difference between columns (2) and (3) is the method of bootstrapping (resampling over individual observations versus clusters), which matters only for the Westfall-Young adjustment. All null hypotheses are true, so lower rejection rates indicate better performance. Each simulation generated 100 panels (clusters) with 10 time periods. The Westfall-Young adjustment is applied using 1,000 bootstraps."
texsave using "`tbldir'/wyoung2.tex", hlines(-4) nofix marker("tab:wyoung2") title("Family-wise rejection proportions at \(\alpha = 0.05\), when the data generating process is serially correlated") footnote("`fn'") varlabels replace

***********************************
* Calculate family-wise error rates for Table 3 (combination of restrictions)
***********************************
use "`outdir'/simulation_multiplefamilyp.dta", clear
gen scenario = "multiplefamilyp"
append using "`outdir'/simulation_lincom.dta"
append using "`outdir'/simulation_nlcom.dta"



* Flag hypotheses that are rejected at alpha = 0.05
foreach v in p pwyoung psidak pbonf {
	assert inrange(`v',0,1)
	gen `v'_05 = `v'<.05
}

* Family-wise error rate: probability of rejecting 1 (or more) hypotheses out of this family of 10 hypotheses
collapse (max) *_*, by(sim scenario) fast

* Calculate what proportion of the time this happens
collapse (mean) *_*, by(scenario) fast
list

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
replace var = "Bonferroni"      if var=="pbonf1_05"
replace var = "Bonferroni-Holm" if var=="pbonf_05"
replace var = "Sidak-Holm"      if var=="psidak_05"
replace var = "Westfall-Young"  if var=="pwyoung_05"

set obs `=_N+2'
replace var = "Num. observations"   if _n==_N-1
replace var = "Num. hypotheses"     if _n==_N

foreach v of varlist multiplefamilyp linear nonlinear {
	replace `v' = 10  if var=="Num. hypotheses" & inlist("`v'","linear","nonlinear")
	replace `v' = 20  if var=="Num. hypotheses" & inlist("`v'","multiplefamilyp")
	replace `v' = 100 if var=="Num. observations"
	
	tostring `v', replace force format(%12.3fc)
	replace `v' = subinstr(`v',".000","",1)
}

label var var "Adjustment method"
label var linear "Linear restriction"
label var nonlinear "Nonlinear restriction"
label var multiplefamilyp "Multiple regressors"

local fn "Notes: Table reports the proportion of 2,000 simulations where at least one null hypothesis in the family was rejected. All null hypotheses are true, so lower rejection rates indicate better performance. Section \ref{SS-multiple regressors} describes the data-generating process used in column (1). Section \ref{SS-combination} describes the data-generating process used in columns (2) and (3). The Westfall-Young adjustment is applied using 1,000 bootstraps."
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

* Flag hypotheses that are rejected at alpha = 0.05
foreach v in p pwyoung pwyoung_permute psidak pbonf {
	assert inrange(`v',0,1)
	gen `v'_05 = `v'<.05
}

* Family-wise error rate: probability of rejecting 1 (or more) hypotheses out of this family of 10 hypotheses
collapse (max) *_05, by(sim scenario) fast

* Calculate what proportion of the time this happens
collapse (mean) *_*, by(scenario) fast
list

***
* Format and output LaTeX -- put bootstrap/permute in 1 column, and sharpnulls in second column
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
replace var = "Bonferroni"      if var=="pbonf1_05"
replace var = "Bonferroni-Holm" if var=="pbonf_05"
replace var = "Sidak-Holm"      if var=="psidak_05"
replace var = "Westfall-Young (bootstrap)"  if var=="pwyoung_05"
replace var = "Westfall-Young (permutation)"  if var=="pwyoung_permute_05"

set obs `=_N+2'
replace var = "Num. observations"   if _n==_N-1
replace var = "Num. hypotheses"     if _n==_N

foreach v of varlist permute strata cluster {
	replace `v' = 10  if var=="Num. hypotheses"
	replace `v' = 100 if var=="Num. observations" & inlist("`v'","permute","strata")
	replace `v' = 1000 if var=="Num. observations" & inlist("`v'","cluster")
	
	tostring `v', replace force format(%12.3fc)
	replace `v' = subinstr(`v',".000","",1)

	replace `v' = "" if `v'=="."
	replace `v' = "Individual"  if var=="Random assignment" & "`v'"=="permute"
	replace `v' = "Stratified"  if var=="Random assignment" & "`v'"=="strata"	
	replace `v' = "Clustered"  if var=="Random assignment" & "`v'"=="cluster"
}

label var var "Adjustment method"
label var permute "Individual"
label var strata "Stratified"
label var cluster "Clustered"

local fn "Notes: Table reports the proportion of 2,000 simulations where at least one null hypothesis in the family was rejected. All null hypotheses are true, so lower rejection rates indicate better performance. In column (1), individuals are randomly assigned to treatment with a probability of 0.5. In column (2), assignment is stratified into 10 equally sized strata. In column (3), treatment is assigned at the cluster level, with 100 clusters of 10 observations each. The Westfall-Young adjustments are applied using 1,000 bootstraps/permutations."
local headerlines `"headerlines2("& \multicolumn{3}{c}{Method of random assignment} \tabularnewline" "\cmidrule{2-4}")"'
texsave using "`tbldir'/wyoung4.tex", hlines(-2) autonumber nofix marker("tab:wyoung4") title("Family-wise rejection proportions at \(\alpha = 0.05\), when treatment is randomized") footnote("`fn'") varlabels `headerlines' replace

cap log close

** EOF
