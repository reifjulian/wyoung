*! wyoung 2.1 22dec2026 by Julian Reif
* 2.1: requires Stata 16. drops replications with missing p-values. fixed bugs affecting tied p-values and permute(). added eps option. improved speed and precision
* 2.0.1: fixed bug affecting permute() when performing nonlinear tests
* 2.0: added permute option (thanks to Adam Sacarny). renamed bootstraps option to reps and set default to 100. fixed factor variables bug
* 1.3.3: fixed bug where unadjusted p-val was reported assuming normality (affected Stata versions 14 and lower only)
* 1.3.2: error handling code added for case where user specifies both detail and noresampling
* 1.3.1: new controls option functionality. old functionality moved to controlsinteract
* 1.3: controls option added
* 1.2: familyp option now supports multiple variables. subgroup option added
* 1.1: familyp option now supports the testing of linear and nonlinear combinations of parameters
* 1.0.5: familyp option now supports factor variables and time-series operators
* 1.0.4: add support for commands that don't store p-values in r(table) (eg ivreg2)
* 1.0.3: better error handling for missing observations
* 1.0.2: cluster bootstrap now required when clustered standard errors are present; force option added
* 1.0.1: cluster bootstrap option added

***
* Notation
***

* K = number of hypotheses = num subgroups X num familyp X num outcomes X num controls
* N = number of bootstraps/permutations

program define wyoung, rclass

	version 16

	* Syntax 1: one model with multiple outcomes (and possibly multiple controls and subgroups)
	syntax [varlist(default=none)], cmd(string) familyp(string) [Reps(numlist int max=1 >0) BOOTstraps(numlist int max=1 >0) weights(varlist) noRESAMPling seed(numlist max=1) strata(varlist) cluster(varlist) subgroup(varname numeric) controls(string asis) controlsinteract(string asis) force detail SINGLEstep familypexp permute(varlist) PERMUTEProgram(string) POSTRESample(string) eps(real 1e-7) replace]

	local outcome_vars "`varlist'"
	
	* Syntax 2: different models
	if "`outcome_vars'"=="" {
	
		* Perform a full trim to remove leading and trailing spaces from the cmd() option
		mata: st_local("cmd",strtrim(st_local("cmd")))
	
		* If user did NOT use compound double quotes in cmd(), pass through the string asis. This ensures the -tokenize- command below works properly.
		mata: if( substr(st_local("cmd"),1,1)!=char(96) ) stata("syntax, cmd(string asis) *");;

		* Same for the familyp() option, so that a quoted expression that contains spaces is not split into multiple pieces
		* Pass through the string asis, and then remove the outer compound double quotes, if present
		syntax, familyp(string asis) *
		mata: st_local("familyp",strtrim(st_local("familyp")))
		mata: if( substr(st_local("familyp"),1,2)==char(96)+char(34) & substr(st_local("familyp"),-2,2)==char(34)+char(39) ) st_local(  "familyp", substr(st_local("familyp"), 3, strlen(st_local("familyp"))-4)  );;
	}
		
	local user_cmd "wyoung `0'"
	
	tempfile bs
	tempname mat nlcom_b nlcom_V

	******
	* Error check syntax options
	******	

	* N = number of bootstraps/permutations (default=100). Provide legacy support for bootstraps() option.
	if "`reps'"!="" & "`bootstraps'"!="" {
		di as error "cannot specify both reps() and bootstraps()"
		exit 198
	}
	if "`reps'"=="" local reps `bootstraps'
	if "`reps'`bootstraps'"=="" local reps=100	
	local N = `reps'

	* Numerical tolerance for comparing resampled p-values to the observed p-value
	if mi(`eps') | `eps'<0 {
		di as error "{bf:eps()} must be greater than or equal to zero"
		exit 198
	}

	* Seed option
	if !mi("`seed'") {
		cap set seed `seed'
		if _rc {
			di as error "invalid syntax for option seed()"
			set seed `seed'
		}
	}
	
	* Strata and cluster options
	if "`resampling'"!="noresampling" {
		foreach option in strata cluster {
			foreach v of local `option' {
				quietly count if mi(`v')
				if r(N)>0 {
					if mi("`force'") {
						di as error "`option' variable " as result "`v'" as error " has missing values; specify {bf:force} to override"
						exit 459
					}
					di as error "Warning: `option' variable " as result "`v'" as error " has missing values" _n
				}
			}
		}
	}

	if !mi("`strata'") local strata_option "strata(`strata')"
	
	if !mi("`cluster'") {
		local cluster_option "cluster(`cluster')"
		
		* Bootstrapping will require a cluster ID variable, which replaces the cluster variable in each bootstrap sample. Only one cluster variable is supported
		if "`permute'"=="" {
			if `: word count `cluster''>1 {
				di as error "only one variable may be specified in {bf:cluster()} when bootstrapping"
				exit 103
			}
			tempvar id_cluster
			local idcluster_option "idcluster(`id_cluster')"
		}
		
		* Permutation vars must be constant within strata/cluster groups
		if "`permute'"!="" {
			foreach v of varlist `permute' {
				cap _wyoung_assert_constant `v', by(`strata' `cluster')
				if _rc {
					di as err "permutation variable `v' is not constant within clusters"
					exit 9
				}
			}
		}
	}
	
	* Permute option (default is bootstrapping)
	if "`permute'"!="" {
		foreach v of varlist `permute' {
			cap assert !mi(`v')
			if _rc & "`force'"=="" {
				di as error "permutation variable " as result "`v'" as error " has missing values; specify {bf:force} to override"
				exit 416
			}
			if _rc & "`force'"!="" {
				di as error "Warning: permutation variable " as result "`v'" as error " has missing values" _n
			}
		}
	}
	
	* Permute program option (default is _wyoung_shuffle)
	if `"`permuteprogram'"'!="" {

		if "`permute'"=="" {
			di as error "permute() required when specifying permuteprogram()"
			exit 198
		}
	
		* Split out cmd name and cmd options
		gettoken permutecmd 0: permuteprogram, parse(" ,")
		cap syntax [, *]
		if _rc {
			di as error "invalid syntax for option permuteprogram(); options must follow a comma, e.g., {bf:permuteprogram(myprogram, myoption)}"
			exit 198
		}
		local permutecmd_options `"`options'"'
		
		* Confirm valid program was passed as argument. The program can be loaded in memory (e.g., defined in a do-file) or stored in an ado-file
		cap program list `permutecmd'
		if _rc cap which `permutecmd'
		if _rc & "`permutecmd'"!="_wyoung_shuffle" {
			di as error "permuteprogram(): program " as result "`permutecmd'" as error " not found"
			exit 199
		}
	}
	else local permutecmd _wyoung_shuffle

	if `"`postresample'"'!="" & "`resampling'"=="noresampling" {
		di as error "cannot specify both postresample() and noresampling"
		exit 198
	}

	* Detail options
	if "`detail'"!="" & "`resampling'"=="noresampling" {
		di as error "cannot specify both the detail and noresampling options"
		exit 198
	}

	* Subgroup option
	local num_subgroups = 1
	qui if "`subgroup'"!="" {
		
		if mi("`outcome_vars'") {
			di as error "subgroup() option not allowed when employing Syntax 2 of wyoung"
			exit 198
		}
		
		* Ensure subgroups are all integers
		cap assert `subgroup'==int(`subgroup') if !mi(`subgroup')
		if _rc {
			di as error "noninteger values not allowed in option subgroup()"
			exit 109
		}

		* Automatic stratification by subgroup must keep clusters intact
		if mi("`strata'") & "`resampling'"!="noresampling" {
			if !mi("`cluster'") {
				cap _wyoung_assert_constant `subgroup', by(`cluster')
				if _rc==9 {
					di as error "clusters span multiple subgroups"
					di as error "automatic stratification by subgroup would split clusters"
					di as error "specify {bf:strata()} explicitly"
					exit 198
				}
				else if _rc error _rc
			}
			local strata_option "strata(`subgroup')"
		}
		
		* Subgroup option not allowed with a command that contains an "if" 
		if strpos(`"`cmd'"', " if ") {
			di as error "if expressions not allowed when specifying subgroup()"
			exit 198
		}
		
		levelsof `subgroup'
		local subgroup_vals `"`r(levels)'"'
		local num_subgroups : word count `subgroup_vals'
	}
	
	* CONTROLVARS needs to be specified with either controls() or controlsinteract()
	if strpos(`"`cmd'"'," CONTROLVARS") & (`"`controlsinteract'"'=="" & `"`controls'"'=="") {
		di as error "cannot have {it:CONTROLVARS} without specifying option {cmd:controls()} or {cmd:controlsinteract()}"
		exit 198		
	}	
	
	* Cannot specify both controls() and controlsinteract()
	if (`"`controlsinteract'"'!="" & `"`controls'"'!="") {
		di as error "cannot specify both {cmd:controls()} and {cmd:controlsinteract()}"
		exit 198
	}
	
	* Controls options
	*   controlsinteract(): multiplies number of hypotheses being tested
	*   controls(): simple 1:1 substitution, no increase in number of hypotheses
	local num_sets_controls = 1
	qui if `"`controlsinteract'`controls'"'!="" {
		
		if `"`controlsinteract'"'!="" local controls_optname "controlsinteract"
		else                          local controls_optname "controls"
		
		if mi("`outcome_vars'") {
			di as error "`controls_optname'() option not allowed when employing Syntax 2 of wyoung"
			exit 198
		}
		
		if !strpos("`cmd'"," CONTROLVARS") {
			di as error "did not specify {it:CONTROLVARS} in option {cmd:cmd()}"
			exit 198
		}		
		
		* Split out the different control sets. A set can be empty (""), and can include factor variables and time-series operators
		local controls_rest `"`controlsinteract'`controls'"'
		mata: st_local("controls_rest",strtrim(st_local("controls_rest")))
		
		* Remove the outer compound double quotes, if present
		mata: if( substr(st_local("controls_rest"),1,2)==char(96)+char(34) & substr(st_local("controls_rest"),-2,2)==char(34)+char(39) ) st_local(  "controls_rest", strtrim(substr(st_local("controls_rest"), 3, strlen(st_local("controls_rest"))-4))  );;

		local k = 0
		while `"`controls_rest'"' != "" {
			local k = `k'+1
			
			gettoken controls_set controls_rest : controls_rest

			* Perform a full trim to remove leading and trailing spaces
			mata: st_local("controls_set",strtrim(st_local("controls_set")))
			mata: st_local("controls_rest",strtrim(st_local("controls_rest")))
			
			if `"`controls_set'"'!="" {
				cap fvunab controls_tmp : `controls_set'
				if _rc {
					noi di as error "invalid varlist specified in option {cmd:`controls_optname'()}:"
					fvunab controls_tmp : `controls_set'
				}
			}

			local controlvars_`k' `"`controls_set'"'
		}
		
		if "`controls_optname'"=="controlsinteract" local num_sets_controls = `k'
		else {
			local tmp : word count `outcome_vars'
			if `k'!=`tmp' {
				di as error "Number of varlists in controls() option does not equal the number of outcomes"
				exit 198
			}
		}
	}
	
	******
	* Syntax 1: user specifies varlist that will replace "OUTCOMEVAR"
	******
	if "`outcome_vars'"!="" {

		local num_outcomes : word count `outcome_vars'
		
		* If user specified familypexp (rare), then the input is a single lincom/nlcom expression, not a varlist
		local num_familypvars = 1
		if "`familypexp'"=="" {
			_wyoung_fvexpandnobase `familyp'
			local familyp `r(varlist)'
			local num_familypvars : word count `familyp'
		}

		* Ensure that "OUTCOMEVAR" is present in the command. It must be a whole word, i.e., not adjacent to a letter, number, or underscore
		local outcomevar_regex "^(.*[^A-Za-z0-9_])?OUTCOMEVAR([^A-Za-z0-9_].*)?$"
		if !regexm(`"`cmd'"',"`outcomevar_regex'") {
			di as error "did not specify {it:OUTCOMEVAR} in option {cmd:cmd()}"
			exit 198
		}
		
		* If weights are specified, ensure there is exactly one weight variable for each outcome
		* Note: this option is undocumented
		if "`weights'"!="" {
			
			local num_weightvars : word count `weights'
			if "`num_weightvars'"!="`num_outcomes'" {
				di as error "number of weight vars = `num_weightvars' != `num_outcomes' = number of outcomes"
				exit 198
			}
			
			forval w = 1/`num_weightvars' {
				tokenize `weights'
				local weightvar_`w' ``w''
			}
		}

		* K = number of hypotheses = subgroups X outcomes X family pvars X control sets
		local K = `num_subgroups' * `num_familypvars' * `num_outcomes' * `num_sets_controls'
		
		* For each hypothesis k=1...K, define the outcome, familyp, and regression command
		local k = 1
		forval s = 1/`num_subgroups' {
			
			if "`subgroup'"!="" {
				tokenize `subgroup_vals'
				local subgroup_touse "``s''"
			}
					
			forval f = 1/`num_familypvars' {
				
				if `num_familypvars'==1 local familyp_touse "`familyp'"
				else {
					tokenize `familyp'
					local familyp_touse "``f''"
				}
				
				forval c = 1/`num_sets_controls' {
					
					* Default is blank; otherwise controlsinteract() option operates here; overwritten below if controls() was specified instead
					local controls_touse "`controlvars_`c''"
					
					forval i = 1/`num_outcomes' {
						
						if `"`controls'"'!="" local controls_touse "`controlvars_`i''"

						tokenize `outcome_vars'
						local outcomevar_`k' "``i''"
						local familyp_`k' "`familyp_touse'"
						local subgroup_`k' "`subgroup_touse'"
						local controls_`k' "`controls_touse'"
						
						* Baseline regression (note: WEIGHTVAR substitution here is an undocumented feature; WEIGHTVAR is numbered from i=1...num_outcomes)
						local cmdline_`k' `"`cmd'"'
						local j = 0
						while regexm(`"`cmdline_`k''"',"`outcomevar_regex'") & `j'<100 {
							local cmdline_`k' = regexs(1) + "`outcomevar_`k''" + regexs(2)
							local j = `j'+1
						}
						local cmdline_`k': subinstr local cmdline_`k' "WEIGHTVAR"  "`weightvar_`i''"
						local cmdline_`k': subinstr local cmdline_`k' "CONTROLVARS"  "`controls_`k''"
						
						* Subgroup option: insert an if clause in front of the comma that begins the options (if present)
						if "`subgroup'"!="" {
							local tmp `"`cmdline_`k''"'
							
							* Find the first comma that is not inside parentheses or double quotes, e.g., skip the comma in "L(0,1).x". (ASCII codes: 34=double quote, 40=left paren, 41=right paren, 44=comma)
							local index_comma = 0
							local paren_depth = 0
							local in_quotes = 0
							local c = 0
							while `c'<strlen(`"`tmp'"') & `index_comma'==0 {
								local c = `c'+1
								mata: st_local("char_code", strofreal(ascii(substr(st_local("tmp"),`c',1))))
								if `char_code'==34               local in_quotes = !`in_quotes'
								else if `in_quotes'              continue
								else if `char_code'==40          local paren_depth = `paren_depth'+1
								else if `char_code'==41          local paren_depth = `paren_depth'-1
								else if `char_code'==44 & `paren_depth'<=0 local index_comma = `c'
							}
							
							if `index_comma'==0 {
								local cmd_part1 `"`tmp'"'
								local cmd_part2 ""
							}
							else {
								mata: st_local("cmd_part1", substr(st_local("tmp"), 1, `index_comma'-1))
								mata: st_local("cmd_part2", substr(st_local("tmp"), `index_comma', .))
							}

							local cmdline_`k' `"`cmd_part1' if `subgroup'==`subgroup_touse'`cmd_part2'"'
						}

						local k = `k'+1
					}
				}
			}
		}
	}
	
	******
	* Syntax 2: user specifies each individual model
	******
	else {

		* Split out the different models
		tokenize `"`cmd'"'

		local k = 0
		while `"`1'"' != "" {
			local k = `k'+1

			* Perform a full trim to remove leading and trailing spaces
			mata: st_local("1",strtrim(st_local("1")))

			* Strip leading and trailing quotes, if present (occurs when user specifies compound double quotes)
			mata: if( substr(st_local("1"),1,1)==char(34) & substr(st_local("1"),-1,1)==char(34) ) st_local(  "1", substr(st_local("1"), 2, strlen(st_local("1"))-2)  );;

			local cmdline_`k' `"`1'"'
			macro shift
		}
		
		* K = number of hypotheses = number of models
		local K = `k'
		
		* Split out the familyp variable/exp that corresponds to each model
		tokenize `"`familyp'"'

		local k = 0
		while `"`1'"' != "" {
			local k = `k'+1

			* Perform a full trim to remove leading and trailing spaces
			mata: st_local("1",strtrim(st_local("1")))

			* Strip leading and trailing quotes, if present (occurs when user specifies compound double quotes)
			mata: if( substr(st_local("1"),1,1)==char(34) & substr(st_local("1"),-1,1)==char(34) ) st_local(  "1", substr(st_local("1"), 2, strlen(st_local("1"))-2)  );;

			local familyp_`k' `"`1'"'
			if "`familypexp'"=="" fvunab familyp_`k' : `familyp_`k''
			
			macro shift
		}		
		local num_familypvars = `k'
		
		* If user specifiy only a single family p command, assume it applies to all models
		if `num_familypvars'==1 {
			forval k = 2/`K' {
				local familyp_`k' `familyp_1'
			}				
		}
		else if `num_familypvars'!= `K' {
			di as error "Number of familyp commands, `num_familypvars', does not match number of models, `K'"
			exit 198
		}
		
		* num_outcomes = 0 indicates syntax 2 was called
		local num_outcomes = 0
	}
	
	******
	* Step 1: Estimate the initial, unadjusted models
	******
	di as text "Estimating family-wise adjusted {it:p}-values for " as result `K' as text " hypothesis tests"

	qui forval k = 1/`K' {

		* Display headers at the start of each set of outcomes (num_outcomes = 0 indicates syntax 2, where headers are displayed for every model)
		local header = inlist(`num_outcomes',0,1) | mod(`k',`num_outcomes')==1
		if "`subgroup'"!="" & `header'            noi di as text _n "subgroup: " as result `"`subgroup_`k''"'
		else if `header'                          noi di as text ""
		if `header'                               noi di as text "familyp: " as result `"`familyp_`k''"'
		if `"`controlsinteract'"'!="" & `header'  noi di as text "controls: " as result `"`controls_`k''"'
		
		noi di in yellow _skip(4) `"`cmdline_`k''"'
	
		tempname p_`k' pstar_`k'

		* Run regression k
		`cmdline_`k''
		
		local N_`k' = e(N)
		if "`e(vce)'"=="cluster" | !mi("`e(clustvar)'") local vce_cluster 1
		if !mi("`e(depvar)'") local outcomevar_`k' "`e(depvar)'"
		
		* Calculate _b, _se, and the associated unadjusted p-val using lincom (or nlcom if _rc==131, which indicates nonlinearity)
		cap lincom `familyp_`k''
		if !_rc {
			local beta_`k' = r(estimate)
			local stderr_`k' = r(se)
			scalar `p_`k'' = r(p)
		}
		else if _rc==131 {
			cap nlcom `familyp_`k''
			if !_rc {
				
				matrix `nlcom_b' = r(b)
				matrix `nlcom_V' = r(V)
				
				local beta_`k' = `nlcom_b'[1,1]
				local stderr_`k' = sqrt(`nlcom_V'[1,1])
				scalar `p_`k'' = 2*normal(-abs(`beta_`k''/`stderr_`k''))					
				matrix drop `nlcom_b' `nlcom_V'
			}
			else {
				noi di as error _n `"`familyp_`k'' is invalid syntax for {cmd:lincom} and {cmd:nlcom}"'
				error _rc
			}
		}
		else {
			noi di as error "The following error occurred when running the command " as result `"lincom `familyp_`k'':"'
			lincom `familyp_`k''
		}
		
		* Ensure that beta and pval are recovered
		if `beta_`k''==. {
			noi di as error "coefficient estimate for " as result "`familyp_`k''" as error " not available after running the command " as result `"`cmdline_`k''"'
			exit 504			
		}		
		
		if `p_`k''==. {
			noi di as error "p-value not available when running the command " as result `"`cmdline_`k''"'
			exit 504
		}
	}

	* Issue error if user is estimating a model with clustered standard errors AND did not specify a resampling cluster (unless force option specified). Not relevant if there is no resampling
	if "`vce_cluster'"=="1" & mi("`cluster'") & "`resampling'"!="noresampling" {
		if mi("`force'") {
			di as error "estimating model with clustered standard errors, but {bf:cluster()} option was not specified; specify {bf:force} to override"
			exit 198
		}
		else {
			di as error "Warning: estimating model with clustered standard errors, but {bf:cluster()} option was not specified" _n
		}
	}

	preserve
	
	******
	* Resample the data and calculated Westfall-Young adjusted p-vals
	******	
	if "`resampling'"!="noresampling" {
		
		if "`permute'"=="" noi di as text _n "Performing " as result "`reps' " as text "bootstrap replications..."
		else               noi di as text _n "Performing " as result "`reps' " as text "permutations..."		

		***
		* Step 2(a). Loop over each sample i and calculate pstar's
		***
		
		* Order the hypotheses so that those sharing the same command are adjacent. This allows each distinct model to be estimated only once per sample
		local k_order ""
		forval k = 1/`K' {
			if strpos(" `k_order' "," `k' ") continue
			local k_order `k_order' `k'
			forval j = `=`k'+1'/`K' {
				if `"`cmdline_`j''"'==`"`cmdline_`k''"' & !strpos(" `k_order' "," `j' ") local k_order `k_order' `j'
			}
		}
		
		* Results from each sample are posted to a file
		tempname bs_post
		if !mi("`detail'") postfile `bs_post' float(i k) double(pstar p) long(N) using "`bs'"
		else               postfile `bs_post' float(i k) double(pstar p)          using "`bs'"
		
		qui forval i = 1/`N' {

			* Do a permutation, OR draw a random sample with replacement
			if "`permute'"!="" {
				
				* Default permute program is _wyoung_shuffle
				`permutecmd' `permute', `strata_option' `cluster_option' `permutecmd_options' 
            }
            else {
                bsample, `strata_option' `cluster_option' `idcluster_option'
				
				* Replace the cluster variable with the new cluster ID, keeping its position in the dataset
				if "`cluster'"!="" {
					order `id_cluster', before(`cluster')
					drop `cluster'
					ren `id_cluster' `cluster'
				}				
            }

			* Prepare the resampled data once for all models
			if `"`postresample'"'!="" {
				cap noi qui `postresample'
				if _rc {
					local rc = _rc
					noi di as error `"postresample() failed in replication `i': `postresample'"'
					exit `rc'
				}
			}

			* Calculate pstar for each model, using test or testnl
			local cmdline_prev ""
			qui foreach k of local k_order {

				* Estimate the model, unless it is the same model that was just estimated
				if `"`cmdline_`k''"'!=`"`cmdline_prev'"' {
					cap `cmdline_`k''
					if _rc {
						noi di as error _n "The following error occurred when running the command " as result `"`cmdline_`k''"' as error " on a bootstrap/permutation sample:"
						error _rc
					}
					local cmdline_prev `"`cmdline_`k''"'
				}
				local Ni_`k' = e(N)

				* Under permutation (randomization inference), which breaks link between X and Y, we test the null coef = 0. Under bootstrapping, which preserves link between X and Y, we test coef = original beta
				if ("`permute'"!="") local complete_null = 0
				else                 local complete_null = `beta_`k''

				cap test `familyp_`k'' == `complete_null'
				if _rc==131 {
					cap testnl `familyp_`k'' == `complete_null'
					if _rc {
						noi di as error _n `"`familyp_`k'' is invalid syntax for {cmd:test} and {cmd:testnl}"'
						error _rc
					}
				}
				else if _rc {
					noi di as error _n "The following error occurred when running the command " as result `"test `familyp_`k'' == `complete_null'"' as error " on a bootstrap/permutation sample:"
					test `familyp_`k'' == `complete_null'
				}
				scalar `pstar_`k'' = r(p)
			}
			
			* Store results from each model k
			forval k = 1/`K' {
				if !mi("`detail'") post `bs_post' (`i') (`k') (`pstar_`k'') (`p_`k'') (`Ni_`k'')
				else               post `bs_post' (`i') (`k') (`pstar_`k'') (`p_`k'')
			}
			
			restore, preserve
		}
		postclose `bs_post'

		***
		* Calculate Westfall-Young adjusted p-vals
		***
		use "`bs'", clear

		* A resampled p-value is missing when it cannot be calculated (e.g., the coefficient is omitted from the model in that sample).
		* Following -bootstrap-, drop these incomplete replications and base the adjusted p-values on the complete replications only.
		qui gen byte pstar_missing = mi(pstar)
		sort i k
		qui by i: egen byte incomplete = max(pstar_missing)
		qui count if incomplete==1 & k==1
		local N_misreps = r(N)
		local N_reps = `N' - `N_misreps'
		if `N_misreps'>0 {

			if `N_reps'==0 {
				noi di as error _n "p-values could not be calculated in any of the `N' replications"
				exit 504
			}

			noi di as error _n "Warning: one or more p-values could not be calculated in `N_misreps' of `N' replications; adjusted p-values are based on the `N_reps' complete replications"
			qui forval k = 1/`K' {
				count if pstar_missing==1 & k==`k'
				if r(N)>0 noi di as text "    p-value missing in " as result r(N) as text " replications: " as result `"`cmdline_`k''"' as text ", familyp: " as result `"`familyp_`k''"'
			}

			qui drop if incomplete==1
		}
		drop pstar_missing incomplete

		* Step 2(b). Enforce monotonicity with successive minima to produce step-down p-values. Include -k in the sort to break ties in the same order as in step 5 ("sort p k").
		gsort i -p -k
		qui by i: gen double qstar = pstar if _n==1
		qui by i: replace qstar = min(qstar[_n-1],pstar) if _n>1
		
		* Define minimum for single-step p-value
		qui by i: egen double qstar1 = min(pstar)
		
		if !mi("`detail'") local Nstats "(mean) Navg=N (min) Nmin=N (max) Nmax=N"

		* Steps 3 and 4. Calculate step-down and single-step Westfall-Young adjusted p-value
		* A resampled p-value that should equal the observed p-value exactly (e.g., a permutation that reproduces the observed assignment) can differ from it in the last bits.
		* Count these ties by using a relative tolerance, which, unlike an absolute tolerance, does not merge distinct small p-values.
		qui gen byte counter  = qstar <=p*(1+`eps')
		qui gen byte counter1 = qstar1<=p*(1+`eps')
		collapse (sum) counter* `Nstats', by(k) fast
		qui gen double pwyoung  = counter /`N_reps'
		qui gen double pwyoung1 = counter1/`N_reps'
		drop counter*
		
		assert pwyoung<=pwyoung1
	}
	qui else {
		drop *
		set obs `K'
		gen k = _n
	}
	
	******
	* Enforce monotonicity, format results, and calculate some additional adjustments
	******	
	
	* Fill in descriptive information
	qui gen model=""
	qui gen outcome=""
	qui gen double coef = .
	qui gen double stderr = .
	qui gen double p = .
	qui gen familyp = ""
	if !mi("`subgroup'") qui gen double subgroup = .
	if !mi(`"`controlsinteract'"') qui gen controlspec = ""
	if !mi("`detail'") qui gen long N = .

	qui forval k = 1/`K' {
		replace model = `"`cmdline_`k''"'      if k==`k'
		replace outcome = "`outcomevar_`k''"   if k==`k'
		replace coef = `beta_`k''              if k==`k'
		replace stderr = `stderr_`k''          if k==`k'
		replace p  = `p_`k''                   if k==`k'
		replace familyp = "`familyp_`k''"                                          if k==`k'
		if !mi("`subgroup'")           replace subgroup = `subgroup_`k''           if k==`k'
		if !mi(`"`controlsinteract'"') replace controlspec = "`controls_`k''"      if k==`k'
		if !mi("`detail'")             replace N        = `N_`k''                  if k==`k'
	}	
	
	* Step 5. Enforce monotonicity using successive maximization.  Include k in the sort to break ties.
	sort p k
	qui cap replace pwyoung  = max(pwyoung[_n-1]  ,pwyoung)   if _n>1
	qui cap replace pwyoung1 = max(pwyoung1[_n-1] ,pwyoung1)  if _n>1

	* Calculate Holm-Bonferroni and Holm-Sidak step-down corrections
	tempvar j
	qui gen `j' = _N-_n+1
	
	qui gen double pbonf = min(p*`j',1) if _n==1
	qui replace    pbonf = min(max(p*`j',pbonf[_n-1]),1) if _n>1

	* Note: 1-(1-p)^j is calculated as -expm1(j*ln1m(p)), which is accurate for very small values of p
	* Handle p=1 explicitly because ln1m(1) returns missing
	qui gen double psidak = cond(p==1, 1, -expm1(`j'*ln1m(p)))
	qui replace    psidak = max(psidak,psidak[_n-1]) if _n>1
	
	if !mi("`detail'") local Ns "N Navg Nmin Nmax"
	if !mi("`subgroup'") local subgroup subgroup
	if !mi(`"`controlsinteract'"') local controlspec controlspec
	
	label var pbonf "Bonferroni-Holm p-value"
	label var psidak "Sidak-Holm p-value"
	label var stderr "Unadjusted standard error"
	label var p  "Unadjusted p-value"
	cap label var pwyoung   "Westfall-Young adjusted p-value"
	cap label var pwyoung1 "Westfall-Young adjusted p-value (single-step)"
	cap label var N "Number of obs"
	cap label var Navg "Average number of obs (reps)"
	cap label var Nmin "Min number of obs (reps)"
	cap label var Nmax "Max number of obs (reps)"
	
	assert psidak<=pbonf+0.00000000001
	foreach v of varlist p* {
		assert `v'<=1
	}
	
	* Single-step values
	if !mi("`singlestep'")  {
		gen double pbonf1 = min(`K'*p,1)
		gen double psidak1 = cond(p==1, 1, -expm1(`K'*ln1m(p)))
		label var pbonf1 "Bonferroni p-value (single-step)"
		label var psidak1 "Sidak p-value (single-step)"
	}
	else cap drop pwyoung1
	
	sort k
	drop `j'
	order k model outcome `controlspec' familyp `subgroup' coef stderr p `Ns'
	list
	
	mkmat coef stderr p*, matrix(`mat')
	
	* Label the rows of the matrix with outcome:familyp, when these are valid matrix row names (e.g., familyp is not an expression)
	local rownames ""
	local roweqs ""
	forval k = 1/`K' {
		local rownames `"`rownames' `familyp_`k''"'
		local roweqs "`roweqs' `outcomevar_`k''"
	}
	if `: word count `rownames''==`K' cap matrix rownames `mat' = `rownames'
	if `: word count `roweqs''==`K'   cap matrix roweq    `mat' = `roweqs'
	
	if "`replace'"=="replace" restore, not
	
	******
	* Return values. Clear e(), which otherwise contains the last model that was estimated
	******
	ereturn clear
	return matrix table `mat'

	if "`resampling'"!="noresampling" {
		return scalar N_reps = `N_reps'
		return scalar N_misreps = `N_misreps'
	}

	return local cmdline `user_cmd'
	return local cmd wyoung
end

* Assert that a variable is constant within groups. sortpreserve leaves the sort order of the data unchanged, which matters because resampling results depend on it
program define _wyoung_assert_constant, sortpreserve

	syntax varname, by(varlist)

	bysort `by' (`varlist'): assert `varlist'[1]==`varlist'[_N]
end

* Default permutation program
program define _wyoung_shuffle

	syntax varlist(min=1) [, strata(varlist) cluster(varlist)]

	tempvar randsort clfirst n_init

	* If no cluster var is specified, each individual observation will be a "cluster"
	if "`cluster'"=="" {
		tempvar cluster
		gen long `cluster' = _n
	}

	* Identify first observation in each cluster
	sort `strata' `cluster', stable
	by `strata' `cluster': gen byte `clfirst' = 1 if _n==1		
	
	* Within strata, for all first observations within clusters, save their position in the data set
	sort `strata' `clfirst', stable
	by `strata' `clfirst': gen long `n_init' = _n if `clfirst'!=.
	
	* Reshuffle these first observations within strata, and take the treatment status from the observation which was at this position before
	gen double `randsort' = runiform()
	sort `strata' `clfirst' `randsort', stable
	local j = 0
	foreach var in `varlist' {		
		local j = `j'+1
		tempvar new`j'
		local type : type `var'
		by `strata' `clfirst': gen `type' `new`j'' = `var'[`n_init']
	}
	
	* Copy treatment status to all observations in the same cluster
	sort `strata' `cluster' `clfirst', stable
	local j = 0
	foreach var in `varlist' {
		local j = `j'+1
		by `strata' `cluster': replace `new`j'' = `new`j''[_n-1] if mi(`new`j'')
		replace `var' = `new`j''
		drop `new`j''
	}
end

program _wyoung_fvexpandnobase
    
	* Record original setting
	local fvbase = c(fvbase)
	set fvbase off

	cap noi fvexpand `0'

	* Restore original setting
	set fvbase `fvbase'

	if _rc exit _rc
end

** EOF
