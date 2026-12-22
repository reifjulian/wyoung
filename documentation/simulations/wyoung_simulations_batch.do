*********************************************************************************************************************
*********************************************************************************************************************
* This script runs one batch of simulations for one scenario. It is called by wyoung_simulations.do, which runs many batches in parallel
*
* Arguments:
*   1: scenario (normal, subgroup, lognormal, correlated, cluster, lincom, nlcom, multiplefamilyp, permute, permutestrata, permutecluster)
*   2: number of the first simulation in this batch
*   3: number of the last simulation in this batch
*   4: NBOOT, the number of bootstraps/permutations employed by the Westfall-Young command for each simulation
*   5: NOBS, the sample size
*
* Example: do wyoung_simulations_batch.do normal 1 200 1000 100
*********************************************************************************************************************
*********************************************************************************************************************
clear
adopath ++ "../../src"
version 18
set more off
program drop _all
tempfile results t

args scen first last NBOOT NOBS
foreach arg in scen first last NBOOT NOBS {
	if mi("``arg''") {
		di as error "wyoung_simulations_batch.do requires 5 arguments: scenario, first simulation, last simulation, NBOOT, NOBS"
		exit 198
	}
}
if !inlist("`scen'","normal","subgroup","lognormal","correlated","cluster","lincom") & !inlist("`scen'","nlcom","multiplefamilyp","permute","permutestrata","permutecluster") {
	di as error "unknown scenario: `scen'"
	exit 198
}

* Many batches run at the same time, so each one uses a single processor
cap set processors 1

* Simulation intermediate results are outputted here
local outdir "output"
cap mkdir "`outdir'"
cap mkdir "`outdir'/batches"
cap mkdir "`outdir'/logs"

log using "`outdir'/logs/simulation_`scen'_`first'_`last'.log", text replace name(batch)

* Record the start time
local start_time = clock(c(current_date) + " " + c(current_time), "DMY hms")
di "Start date and time: $S_DATE $S_TIME"

***********************************
* Run simulations `first' through `last' for the scenario
***********************************

qui {

	* Batches within a scenario use distinct random-number streams. Across scenarios, batches with
	* the same first simulation index reuse the same stream and seed. See -help set rngstream-.
	set rng mt64s
	set rngstream `first'
	set seed 20

	forval s = `first'/`last' {
	
		noi di "`scen' `s'"
		drop _all
		set obs `NOBS'
		
		***
		* Normal data, no correlations: Standard inference over-rejects (>5% rejection rate). Sidak-Holm correction should be accurate (5% error rate), and Westfall-Young should be similar
		***
		if "`scen'"=="normal" {
			gen x = rnormal(0,1)
			qui forval y = 1/10 {		
				gen e_`y' = rnormal(0,1)
				gen y_`y' = e_`y'
			}
			wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR x") familyp(x) singlestep replace
			gen long N_reps = r(N_reps)
			gen long N_misreps = r(N_misreps)
		}

		***
		* Subgroups
		***
		if "`scen'"=="subgroup" {
			expand 10
			gen subgroup = mod(_n,10)+1
			gen x = rnormal(0,1)
			gen y = rnormal(0,1)
			
			wyoung, reps(`NBOOT') cmd("_regress y x if subgroup==1" "_regress y x if subgroup==2" "_regress y x if subgroup==3" "_regress y x if subgroup==4" "_regress y x if subgroup==5" "_regress y x if subgroup==6" "_regress y x if subgroup==7" "_regress y x if subgroup==8" "_regress y x if subgroup==9" "_regress y x if subgroup==10") strata(subgroup) familyp(x) singlestep replace
			gen long N_reps = r(N_reps)
			gen long N_misreps = r(N_misreps)
		}
				
		***
		* log-normal data, no correlations: Not only does standard inference over-reject, but also Bonferroni-Holm and Sidak-Holm over-reject despite being "more conservative"
		***
		if "`scen'"=="lognormal" {
			* Mean of lognormal distribution is sqrt(e)=sqrt(exp(1))
			forval y = 1/10 {
				gen y_`y' = exp(rnormal(0,1)) - sqrt(exp(1))
			}
			gen byte dummy=1
			wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR dummy, nocons") familyp(dummy) singlestep replace
			gen long N_reps = r(N_reps)
			gen long N_misreps = r(N_misreps)
		}
		
		***
		* Correlated outcomes: null hypothesis (\beta=0) here is in fact false. Westfall-young rejects more often (i.e., has more power) than Sidak-Holm.
		***
		if "`scen'"=="correlated" {
			* Set all pairwise correlations equal to 0.9
			local elist "e_1"
			matrix c = I(10)
			forval r = 2/10 {
				forval c = 1/`=`r'-1' {
					matrix c[`r',`c']=0.9
				}
				local elist "`elist' e_`r'"
			}
			mata: st_replacematrix("c", makesymmetric(st_matrix("c")))
			drawnorm `elist', cov(c)
			
			local beta = 0.2
			gen x = rnormal(0,1)
			forval y = 1/10 {
				gen y_`y' = `beta'*x + e_`y'
			}
			wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR x") familyp(x) singlestep replace
			gen long N_reps = r(N_reps)
			gen long N_misreps = r(N_misreps)
		}
		
		***
		* Clustered errors: treatment assignment is at the panel level, 10 observations per panel
		***
		if "`scen'"=="cluster" {
		
			gen panel = _n
			
			qui forval y = 1/10 {		
				gen base_`y' = rnormal(0,1)
			}
			gen x_start = rpoisson(5)
			
			* treatment (x) is binary
			expand 10
			bysort panel: gen t = _n
			gen x = t>x_start			
	
			qui forval y = 1/10 {		
				gen e_`y' = rnormal(0,1)			
				gen y_`y' = base_`y' + e_`y'
			}
			
			* Estimate three specifications: (1) clustered standard errors + cluster bootstrap; (2) clustered standard errors + normal bootstrap; (3) iid errors + normal bootstrap
			local current_seed "`c(seed)'"
			preserve
				wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR x, cluster(panel)") familyp(x) singlestep replace cluster(panel)
				gen long N_reps = r(N_reps)
				gen long N_misreps = r(N_misreps)
				gen vce       = "cluster"
				gen bootstrap = "cluster"
				save "`t'", replace
			restore, preserve 
				set seed `current_seed'
				wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR x, cluster(panel)") familyp(x) singlestep replace force
				gen long N_reps = r(N_reps)
				gen long N_misreps = r(N_misreps)
				gen vce       = "cluster"
				gen bootstrap = "standard"
				append using "`t'"
				save "`t'", replace
			restore
				set seed `current_seed'
				wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR x") familyp(x) singlestep replace
				gen long N_reps = r(N_reps)
				gen long N_misreps = r(N_misreps)
				gen vce       = "iid"
				gen bootstrap = "standard"
				append using "`t'"				
		}
		
		***
		* Multiple restrictions
		***
		if "`scen'"=="lincom" {
			gen x1 = rnormal(0,1)
			gen x2 = rnormal(0,1)
			qui forval y = 1/10 {		
				gen e_`y' = rnormal(0,1)
				gen y_`y' = 2*x1 + 0.5*x2 + e_`y'
			}
			
			* Estimate two sets of hypotheses: (1) linear: _b[x1] - 4*_b[x2] = 2 - 4*0.5 = 0 (2) nonlinear: _b[x1]*_b[x2]-1 = 2*0.5 - 1 = 0
			wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR x1 x2") familyp(_b[x1] - 4*_b[x2]) singlestep familypexp replace
			gen long N_reps = r(N_reps)
			gen long N_misreps = r(N_misreps)
			gen scenario = "linear"
		}
		
		if "`scen'"=="nlcom" {
			gen x1 = rnormal(0,1)
			gen x2 = rnormal(0,1)
			qui forval y = 1/10 {		
				gen e_`y' = rnormal(0,1)
				gen y_`y' = 2*x1 + 0.5*x2 + e_`y'
			}
			
			wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR x1 x2") familyp( _b[x1]*_b[x2] - 1) singlestep familypexp replace
			gen long N_reps = r(N_reps)
			gen long N_misreps = r(N_misreps)
			gen scenario = "nonlinear"
		}		
		
		***
		* Multiple family p's specified
		***
		if "`scen'"=="multiplefamilyp" {
			gen byte treat1 = round(runiform(0,1))
			gen byte treat2 = round(runiform(0,1))
			qui forval y = 1/10 {		
				gen e_`y' = rnormal(0,1)
				gen y_`y' = e_`y'
			}
			wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR treat1 treat2") familyp(treat1 treat2) singlestep replace
			gen long N_reps = r(N_reps)
			gen long N_misreps = r(N_misreps)
		}
		
		***
		* Permutation
		***		
		if "`scen'"=="permute" {
			gen treat = round(runiform())
			qui forval y = 1/10 {		
				gen e_`y' = rnormal(0,1)
				gen y_`y' = e_`y'
			}
			
			local current_seed "`c(seed)'"
			preserve
				wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR treat") familyp(treat) singlestep replace
				gen long N_reps = r(N_reps)
				gen long N_misreps = r(N_misreps)
				save "`t'", replace
			restore
				set seed `current_seed'
				wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR treat") familyp(treat) permute(treat) singlestep replace
				gen long N_reps_permute = r(N_reps)
				gen long N_misreps_permute = r(N_misreps)
				drop coef stderr p pbonf* psidak*
				ren pwy* pwy*_permute
				merge 1:1 k model outcome familyp using "`t'", assert(match) nogenerate
		}
		
		***
		* Permutation: stratified randomization
		***
		if "`scen'"=="permutestrata" {

			* Treat half of each of the 10 strata, rounding down for odd stratum sizes
			gen strata = mod(_n,10)
			gen double rand = rnormal()
			sort strata rand
			by strata: gen byte treat = _n<=_N/2

			qui forval y = 1/10 {		
				gen e_`y' = rnormal(0,1)
				gen y_`y' = e_`y'
			}

			local current_seed "`c(seed)'"
			preserve
				wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR treat") familyp(treat) strata(strata) singlestep replace
				gen long N_reps = r(N_reps)
				gen long N_misreps = r(N_misreps)
				save "`t'", replace
			restore
				set seed `current_seed'
				wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR treat") familyp(treat) permute(treat) strata(strata) singlestep replace
				gen long N_reps_permute = r(N_reps)
				gen long N_misreps_permute = r(N_misreps)
				drop coef stderr p pbonf* psidak*
				ren pwy* pwy*_permute
				merge 1:1 k model outcome familyp using "`t'", assert(match) nogenerate
		}
		
		***
		* Permutation: clustered random assignment
		***
		if "`scen'"=="permutecluster" {

			gen clusterid = _n
			gen treat = round(runiform())
			
			* Cluster fixed effect
			qui forval y = 1/10 {		
				gen cluster_fe_`y' = rnormal(0,1)
			}
			
			* Each cluster i has 10 units j
			expand 10
	
			* y_ij = gamma_i + e_ij
			qui forval y = 1/10 {		
				gen e_`y' = rnormal(0,1)			
				gen y_`y' = cluster_fe_`y' + e_`y'
			}
			
			local current_seed "`c(seed)'"
			preserve
				wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR treat, cluster(clusterid)") familyp(treat) singlestep replace cluster(clusterid)
				gen long N_reps = r(N_reps)
				gen long N_misreps = r(N_misreps)
				save "`t'", replace
			restore
				set seed `current_seed'
				wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR treat, cluster(clusterid)") familyp(treat) permute(treat) cluster(clusterid) singlestep replace
				gen long N_reps_permute = r(N_reps)
				gen long N_misreps_permute = r(N_misreps)
				drop coef stderr p pbonf* psidak*
				ren pwy* pwy*_permute
				merge 1:1 k model outcome familyp using "`t'", assert(match) nogenerate				
		}		
		
		***
		* Save results for each simulation
		***
		drop model outcome familyp
		gen sim = `s'
		compress
		if `s'>`first' append using "`results'"
		save "`results'", replace
	}
	
	* Output results for this batch of simulations
	gen NOBS = `NOBS'
	gen NBOOT = `NBOOT'
	compress
	save "`outdir'/batches/simulation_`scen'_`first'_`last'.dta", replace
}

* Report the runtime of this batch
di "End date and time: $S_DATE $S_TIME"
local runtime = (clock(c(current_date) + " " + c(current_time), "DMY hms") - `start_time') / 1000 / 3600
di as text "Runtime (hours): " as result %6.2f `runtime'

log close batch

** EOF
