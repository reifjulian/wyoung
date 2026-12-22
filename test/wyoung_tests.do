local linesize = c(linesize)
adopath ++ "../src"
cscript wyoung adofile wyoung
set linesize `linesize'

clear
version 18
set more off
set tracedepth 1
* set trace on

*********************************************
* Example 1
*********************************************
sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) reps(100) seed(20) replace
cf _all using "compare/examp1.dta"

* Quotes are unnecessary in -cmd-
sysuse auto, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(displacement) reps(100) seed(20) replace
cf _all using "compare/examp1.dta"

* Resampling option
sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) reps(100) seed(20) replace noresampling
cf _all using "compare/examp1.dta"

* noresampling can't be specified with detail
sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) reps(10) seed(20) detail noresampling replace
assert _rc==198

* Compound double quotes
sysuse auto, clear
wyoung, cmd(`" `""regress mpg displacement length""' `""regress headroom displacement length""' `""regress turn displacement length""' "') familyp(displacement) reps(100) seed(20) replace
cf _all using "compare/examp1.dta"

* Compound double quotes with clustering
sysuse auto, clear
wyoung, cmd(`" `""regress mpg displacement length, cluster(foreign)""' `""regress headroom displacement length, cluster(foreign)""' `""regress turn displacement length, cluster(foreign)""' "') cluster(foreign) familyp(displacement) reps(10) seed(20) replace
rename (p*) (new_p*)
merge 1:1 k model outcome familyp using "compare/examp1_cluster.dta", assert(match) nogenerate
foreach v of varlist p* {
	assert abs(`v' - new_`v')<0.0000001
}

* Alternative syntax
sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(_b[displacement]) reps(100) seed(20) replace familypexp
cf k-outcome coef-psidak using "compare/examp1.dta"

sysuse auto, clear
rcof noi wyoung, cmd(`" `""regress mpg displacement length""' `""regress headroom displacement length""' `""regress turn displacement length""' "') familyp(_b[displacement) reps(100) seed(20) replace
assert _rc==111
wyoung, cmd(`" `""regress mpg displacement length""' `""regress headroom displacement length""' `""regress turn displacement length""' "') familyp(_b[displacement]) reps(100) seed(20) replace familypexp
cf k-outcome coef-psidak using "compare/examp1.dta"

sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(_b[displacement]-0) reps(100) seed(20) replace familypexp
cf k-outcome coef-psidak using "compare/examp1.dta"

*********************************************
* Example 2 (alternative syntax)
*********************************************
sysuse auto, clear
wyoung, cmd("regress mpg displacement length" "regress headroom displacement length" "regress turn displacement length") familyp(displacement) reps(100) seed(20) replace
cf _all using "compare/examp1.dta"

*********************************************
* Example 3 (clustered standard errors)
*********************************************
sysuse auto, clear
* rep78 has five missing values. Retain the original bootstrap sample design with force.
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length, cluster(rep78)) cluster(rep78) familyp(displacement) reps(100) seed(20) replace force
ren p* p*_test
merge 1:1 k using "compare/examp3.dta", assert(match) nogenerate
foreach v in p pwyoung pbonf psidak {
	assert abs(`v'-`v'_test)<0.000001
}

* OUTCOMEVAR does not need to be surrounded by spaces, and can appear more than once
sysuse auto, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR) familyp(_cons) familypexp reps(10) seed(20) replace
assert model[1]=="regress mpg" & model[3]=="regress turn"

sysuse auto, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR, robust) familyp(_cons) familypexp reps(10) seed(20) replace
assert model[1]=="regress mpg, robust" & model[3]=="regress turn, robust"

sysuse auto, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR length if !mi(OUTCOMEVAR)) familyp(length) reps(10) seed(20) replace
assert model[1]=="regress mpg length if !mi(mpg)" & model[3]=="regress turn length if !mi(turn)"

sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd(regress price length) familyp(length) reps(10) seed(20)
assert _rc==198

* One outcome with multiple subgroups and familyp variables
sysuse auto, clear
wyoung mpg, cmd(regress OUTCOMEVAR displacement length) familyp(displacement length) subgroup(foreign) reps(10) seed(20) replace
assert _N==4

* Syntax 2: familyp() expressions that contain spaces. All of these forms are equivalent
sysuse auto, clear
wyoung, cmd("regress mpg displacement length" "regress headroom displacement length") familyp("_b[displacement]+_b[length]" "length") familypexp reps(10) seed(20)
matrix A = r(table)
wyoung, cmd("regress mpg displacement length" "regress headroom displacement length") familyp("_b[displacement] + _b[length]" "length") familypexp reps(10) seed(20)
assert mreldif(A,r(table))==0
wyoung, cmd("regress mpg displacement length" "regress headroom displacement length") familyp(`" "_b[displacement] + _b[length]" "length" "') familypexp reps(10) seed(20)
assert mreldif(A,r(table))==0
wyoung, cmd("regress mpg displacement length" "regress headroom displacement length") familyp(`" "_b[displacement] + _b[length]" "length" "') familypexp reps(10) seed(20) replace
assert familyp[1]=="_b[displacement] + _b[length]" & familyp[2]=="length"

* A single expression applies to all models
sysuse auto, clear
wyoung, cmd("regress mpg displacement length" "regress headroom displacement length") familyp("_b[displacement] + _b[length]") familypexp reps(10) seed(20) replace
assert familyp[1]=="_b[displacement] + _b[length]" & familyp[2]=="_b[displacement] + _b[length]"

* Variable names, with and without quotes
sysuse auto, clear
wyoung, cmd("regress mpg displacement length" "regress headroom displacement length") familyp(displacement length) reps(10) seed(20)
matrix A = r(table)
wyoung, cmd("regress mpg displacement length" "regress headroom displacement length") familyp("displacement" "length") reps(10) seed(20)
assert mreldif(A,r(table))==0
wyoung, cmd("regress mpg displacement length" "regress headroom displacement length") familyp(`" "displacement" "length" "') reps(10) seed(20)
assert mreldif(A,r(table))==0

* Missing cluster and strata IDs require force only when resampling
sysuse auto, clear
gen byte treat = rep78>=4
local opts cmd(regress OUTCOMEVAR treat) familyp(treat) reps(5) seed(20)
foreach option in cluster strata {
	rcof noi wyoung mpg, `opts' `option'(rep78)
	assert _rc==459
	wyoung mpg, `opts' `option'(rep78) force
	rcof noi wyoung mpg, `opts' `option'(foreign rep78) permute(treat)
	assert _rc==459
	wyoung mpg, `opts' `option'(foreign rep78) permute(treat) force
	wyoung mpg, `opts' `option'(rep78) noresampling
}

* Failing to specify bootstrap cluster should generate an error when clustering, unless force option is specified
sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length, cluster(rep78)) familyp(displacement) reps(10) seed(20)
assert _rc==198
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length, cluster(rep78)) familyp(displacement) reps(10) seed(20) force

* cluster() is not required when there is no resampling
sysuse auto, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length, cluster(rep78)) familyp(displacement) noresampling

*********************************************
* Subgroup example (two outcomes X two subgroups)
*********************************************

sysuse auto, clear
wyoung, cmd("regress mpg displacement length if foreign==0" "regress headroom displacement length if foreign==0" "regress mpg displacement length if foreign==1" "regress headroom displacement length if foreign==1" ) familyp(displacement) reps(100) seed(20) detail replace
cf _all using "compare/examp_subgroups.dta"
assert "`: type N'"=="long"

* Same, but with compound quoted strings
sysuse auto, clear
wyoung, cmd(`" `""regress mpg displacement length if foreign=="Domestic":origin""' `""regress headroom displacement length if foreign=="Domestic":origin""' `""regress mpg displacement length if foreign=="Foreign":origin""' `""regress headroom displacement length if foreign=="Foreign":origin""' "' ) familyp(displacement) reps(100) seed(20) detail replace
cf outcome-psidak using "compare/examp_subgroups.dta"

* Stratified random sample example
sysuse auto, clear
wyoung, cmd("regress mpg displacement length if foreign==0" "regress headroom displacement length if foreign==0" "regress mpg displacement length if foreign==1" "regress headroom displacement length if foreign==1" ) familyp(displacement) reps(100) seed(20) strata(foreign) detail replace
cf _all using "compare/examp_subgroups_strata.dta"

* reg/areg/reghdfe example
sysuse auto, clear
wyoung mpg headroom turn, cmd("areg OUTCOMEVAR displacement length, absorb(foreign)") familyp(displacement) reps(50) seed(20) replace
cf _all using "compare/examp_areg.dta"

sysuse auto, clear
wyoung mpg headroom turn, cmd("reg OUTCOMEVAR displacement length i.foreign") familyp(displacement) reps(50) seed(20) replace
cf outcome familyp pwyoung using "compare/examp_areg.dta"

sysuse auto, clear
wyoung mpg headroom turn, cmd("reghdfe OUTCOMEVAR displacement length, absorb(foreign)") familyp(displacement) reps(50) seed(20) replace
cf outcome familyp pwyoung using "compare/examp_areg.dta"


* Invalid seeds should generate a syntax error
sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVAR weight length) familyp(weight) reps(10) seed(x)
assert _rc==121

* For main syntax, "OUTCOMEVAR" must be present
sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVA weight length) familyp(weight) reps(10)
assert _rc==198

rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVARS weight length) familyp(weight) reps(10)
assert _rc==198

rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVARweight length) familyp(weight) reps(10)
assert _rc==198


* familyp var must be listed in all regressions
sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(weight) reps(100) seed(20) replace
assert _rc==111

* nbootstraps must be greater than 0; cannot specify both reps() and bootstraps()
sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(weight) reps(0) seed(20) replace
assert _rc==125

sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(weight) reps(5) bootstraps(50) seed(20) replace
assert _rc==198

* clustering example
sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length, cluster(turn)") familyp(displacement) reps(100) seed(20) replace cluster(turn)
cf outcome familyp pwyoung using "compare/examp_cluster.dta"

* Controlsinteract examples
sysuse auto, clear
wyoung mpg headroom, cmd("regress OUTCOMEVAR displacement CONTROLVARS") familyp(displacement) controlsinteract("length weight" "gear_ratio") reps(50) seed(20) replace
cf _all using "compare/controlsinteract.dta"

sysuse auto, clear
wyoung, cmd(`" `""regress mpg displacement length weight""' `""regress headroom displacement length weight""' `""regress mpg displacement gear_ratio""' `""regress headroom displacement gear_ratio""' "') familyp(displacement) reps(50) seed(20) replace
cf _all using "compare/controlsinteract.dta"

sysuse auto.dta, clear
set seed 20
local yvars "mpg headroom turn"
wyoung `yvars', cmd(reg OUTCOMEVAR length CONTROLVARS) controlsinteract("trunk" "weight" "trunk weight") familyp(length) reps(100) replace
cf _all using "compare/controlsinteract2.dta"

* Control var examples
sysuse auto, clear
wyoung mpg headroom, cmd("regress OUTCOMEVAR displacement CONTROLVARS") familyp(displacement) controls("length weight" "gear_ratio") reps(50) seed(20) replace
cf _all using "compare/controls.dta"

sysuse auto, clear
wyoung, cmd(`" `""regress mpg displacement length weight""' `""regress headroom displacement gear_ratio""' "') familyp(displacement) reps(50) seed(20) replace
cf _all using "compare/controls.dta"

webuse abdata, clear
gen lag_w = L.w
gen lag_k = L.k
gen lag_ys = L.ys
wyoung w k ys, cmd("regress OUTCOMEVAR yr1980 CONTROLVARS") familyp(yr1980) controls(lag_w lag_k lag_ys) reps(50) seed(20) replace
keep k p pwyoung pbonf psidak
ren p* p*_test
merge 1:1 k using "compare/controls2.dta", assert(match) nogenerate
foreach v in p pwyoung pbonf psidak {
	assert abs(`v'-`v'_test)<0.000001
}

webuse abdata, clear
gen lag_w = L.w
gen lag_k = L.k
gen lag_ys = L.ys
wyoung, cmd(`" `""regress w yr1980 lag_w""' `""regress k yr1980 lag_k""' `""regress ys yr1980 lag_ys""' "') familyp(yr1980) reps(50) seed(20) replace
ren p* p*_test
merge 1:1 k using "compare/controls2.dta", assert(match) nogenerate
foreach v in p pwyoung pbonf psidak {
	assert abs(`v'-`v'_test)<0.000001
}

sysuse auto, clear
wyoung mpg headroom, cmd("regress OUTCOMEVAR displacement CONTROLVARS") familyp(displacement) controls("length weight" gear_ratio) reps(50) seed(20) replace
cf _all using "compare/controls.dta"

sysuse auto, clear
rcof noi wyoung mpg headroom, cmd("regress OUTCOMEVAR displacement CONTROLVARS") familyp(displacement) controls("length weight" gear_ratio price) reps(50) seed(20) replace
assert _rc==198
rcof noi wyoung mpg headroom, cmd("regress OUTCOMEVAR displacement CONTROLVARS") familyp(displacement) controls("length weight") reps(50) seed(20) replace
assert _rc==198
rcof noi wyoung mpg headroom, cmd("regress OUTCOMEVAR displacement CONTROLVARS") familyp(displacement) controls("length weight" Lweight) reps(50) seed(20) replace
assert _rc==111

sysuse auto, clear
rcof noi wyoung mpg headroom, cmd("regress OUTCOMEVAR displacement CONTROLVARS") familyp(displacement) controls("length weight" gear_ratio) controlsinteract("length weight" "gear_ratio") reps(50) seed(20) replace
assert _rc==198

* Factor variables are allowed in controls() and controlsinteract()
sysuse auto, clear
wyoung mpg headroom, cmd(regress OUTCOMEVAR displacement CONTROLVARS) familyp(displacement) controls("i.foreign c.weight#c.length" "weight") reps(10) seed(20) replace
assert model[1]=="regress mpg displacement i.foreign c.weight#c.length" & model[2]=="regress headroom displacement weight"

sysuse auto, clear
wyoung mpg headroom, cmd(regress OUTCOMEVAR displacement CONTROLVARS) familyp(displacement) controlsinteract("i.foreign" "weight") reps(10) seed(20) replace
assert _N==4
assert controlspec[1]=="i.foreign" & controlspec[3]=="weight"

* An empty set of controls is allowed
sysuse auto, clear
wyoung mpg headroom, cmd(regress OUTCOMEVAR displacement) familyp(displacement) reps(10) seed(20)
matrix A = r(table)
wyoung mpg headroom, cmd(regress OUTCOMEVAR displacement CONTROLVARS) familyp(displacement) controls("" "") reps(10) seed(20)
assert mreldif(A,r(table))==0

sysuse auto, clear
wyoung mpg headroom, cmd(regress OUTCOMEVAR displacement CONTROLVARS) familyp(displacement) controlsinteract("" "weight") reps(10) seed(20) replace
assert _N==4
assert controlspec[1]=="" & controlspec[2]=="" & controlspec[3]=="weight" & controlspec[4]=="weight"

sysuse auto, clear
wyoung mpg headroom, cmd(regress OUTCOMEVAR displacement CONTROLVARS) familyp(displacement) controls("" "weight") reps(10) seed(20) replace
assert _N==2

* Undocumented weights() option 
use "compare/wellness.dta", clear
wyoung spend_0715_0716 spendOff_0715_0716 spendHosp_0715_0716 spendRx_0715_0716 nonzero_spend_0715_0716, familyp(hra_c_yr1) reps(100) seed(11) cmd("_regress OUTCOMEVAR hra_c_yr1 [aw=WEIGHTVAR], robust") weights(covg_0715_0716 covg_0715_0716 covg_0715_0716 covg_0715_0716 constant) replace
keep k p*
ren p* p*_test
merge 1:1 k using "compare/wellness_wy.dta", assert(match) nogenerate
foreach v in p pwyoung pbonf psidak {
	assert abs(`v'-`v'_test)<0.000001
}

***
* Missing data examples
***
* 1) All data missing for one regression
sysuse auto, clear
keep in 1/10
replace mpg=. in 1/10
rcof noi wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) reps(100) seed(20) replace
assert _rc==2000

* 2) Insufficient data to calculate p-val in initial regression
sysuse auto, clear
keep in 1/10
replace mpg=. in 1/7
rcof noi wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) reps(100) seed(20) replace
assert _rc==504

* 3) Missing data in bootstrapped regression
sysuse auto, clear
keep in 1/10
replace mpg=. in 1/6
rcof noi wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) reps(100) seed(20) replace
assert _rc==2001

* 4) Insufficient variation
sysuse auto, clear
replace mpg = 100
rcof noi wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) reps(100) seed(20) replace
assert _rc==504

*****
* ivreg2 example (requires ivreg2 to be installed)
*****

sysuse auto, clear
wyoung trunk foreign rep78, cmd("ivreg2 OUTCOMEVAR (length=price)") familyp(length) reps(100) seed(20) replace
keep k p*
ren p* p*_test
merge 1:1 k using "compare/iv1.dta", assert(match) nogenerate
foreach v in p pwyoung pbonf psidak {
	assert abs(`v'-`v'_test)<0.000001
}

* Generate error if user incorrectly asks for familyp value for the instrument
sysuse auto, clear
rcof noi wyoung trunk foreign rep78, cmd("ivreg2 OUTCOMEVAR (length=price)") familyp(price) reps(100) seed(20) replace
assert _rc == 111

* Failing to specify bootstrap cluster should generate an error when clustering, unless force option is specified. (ivreg2 stores e(vce)="robust cluster", not "cluster")
sysuse auto, clear
rcof noi wyoung trunk foreign, cmd("ivreg2 OUTCOMEVAR (length=price), cluster(rep78)") familyp(length) reps(5) seed(20)
assert _rc == 198
rcof noi wyoung trunk foreign, cmd("ivreg2 OUTCOMEVAR (length=price), cluster(rep78 turn)") familyp(length) reps(5) seed(20)
assert _rc == 198
wyoung trunk foreign, cmd("ivreg2 OUTCOMEVAR (length=price), cluster(rep78)") familyp(length) reps(5) seed(20) force
wyoung trunk foreign, cmd("ivreg2 OUTCOMEVAR (length=price), robust") familyp(length) reps(5) seed(20)

*******************************
* Support for factor variables
*******************************

sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement i.foreign") familyp("1.foreign") reps(5) seed(20) replace
cf model-outcome coef-psidak using "compare/examp_fv.dta"

sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement i.foreign") familyp("i1.foreign") reps(5) seed(20) replace
cf model-outcome coef-psidak using "compare/examp_fv.dta"

sysuse auto, clear
set seed 1
gen fvar = floor(uniform()*3)
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length i.fvar") familyp("1.fvar 2.fvar") reps(5) seed(20) replace
cf _all using "compare/examp_fv2.dta"

* Generate errors if user inputs factor variable that is not estimated
* (1) i0.foreign technically has coefficient (_b[i0.foreign]=0), but `lincom' fails to produce p-val
sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement i.foreign") familyp("i0.foreign") reps(5) seed(20) replace
assert _rc==504

* (2) these vars are not in the regression at all, so `lincom' fails
sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement i.foreign") familyp("i.weight#i.weight") reps(5) seed(20) replace
assert _rc==111

* Generate error if user inputs nonsense factor variables (here, code fails at `_fvexpandnobase')
sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement i.foreign") familyp("i.weight2#i.weight") reps(5) seed(20) replace
assert _rc==111


*********************************************
* Multiple restrictions
*********************************************
sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(length+50*displacement) reps(100) seed(20) replace familypexp
cf _all using "compare/multiple1.dta"

sysuse auto, clear
cap wyoung length headroom price, cmd("regress OUTCOMEVAR mpg weight  turn displacement") familyp(_b[weight]*_b[displacement]=1) reps(100) seed(20) replace familypexp
assert _rc==198
replace length = length*100
replace headroom = headroom*1000
wyoung length headroom price, cmd("regress OUTCOMEVAR mpg weight  turn displacement") familyp(_b[weight]*_b[displacement]-1) reps(100) seed(20) replace familypexp
cf _all using "compare/multiple2.dta"

*********************************************
* Multiple treatments
*********************************************
sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement length) reps(100) seed(20) replace
cf _all using "compare/multiple3.dta"

sysuse auto, clear
wyoung, cmd("regress mpg displacement length" "regress headroom displacement length" "regress turn displacement length" "regress mpg displacement length" "regress headroom displacement length" "regress turn displacement length" ) familyp(displacement displacement displacement length length length) reps(100) seed(20) replace
cf _all using "compare/multiple3.dta"

sysuse auto, clear
wyoung, cmd("regress mpg displacement length" "regress headroom displacement length" "regress turn displacement length" "regress mpg displacement length" "regress headroom displacement length" "regress turn displacement length" ) familyp(`" "displacement" "displacement" "displacement" "length" "length" "length" "') reps(100) seed(20) replace
cf _all using "compare/multiple3.dta"


*********************************************
* subgroup examples
*********************************************

* subgroup() option
sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) subgroup(foreign) reps(100) seed(20) replace
cf _all using "compare/subgroup1.dta"

* Alternative way to replicate the subgroup() option
sysuse auto, clear
wyoung, cmd("regress mpg displacement length if foreign==0" "regress headroom displacement length if foreign==0" "regress turn displacement length if foreign==0" "regress mpg displacement length if foreign==1" "regress headroom displacement length if foreign==1" "regress turn displacement length if foreign==1") familyp(displacement) reps(100) strata(foreign) seed(20) replace
cf _all using "compare/subgroup1.dta"

sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) subgroup(gear_ratio) reps(100) seed(20) replace
assert _rc==109

* Clusters spanning subgroups require explicit strata only when resampling
sysuse auto, clear
gen id = ceil(_n/2)
gen crossed = mod(_n,2)
gen nested = id>18
gen treat = mod(id,2)
gen byte one = 1
local model cmd(regress OUTCOMEVAR treat) familyp(treat) cluster(id)
wyoung mpg, `model' subgroup(crossed) noresampling
foreach method in bootstrap permutation {
	local perm
	if "`method'"=="permutation" local perm permute(treat)
	local opts `model' `perm' reps(5) seed(42)
	rcof noi wyoung mpg, `opts' subgroup(crossed)
	assert _rc==198
	wyoung mpg, `opts' subgroup(crossed) strata(one)
	assert r(N_reps)==5

	* With nested clusters, automatic stratification matches explicit strata
	wyoung mpg, `opts' subgroup(nested)
	matrix A = r(table)
	wyoung mpg, `opts' subgroup(nested) strata(nested)
	assert mreldif(A,r(table))==0
}

* Adjacent integer subgroup IDs above the float precision limit must remain distinct
sysuse auto, clear
gen double big = 16777216 + mod(_n,2)
wyoung mpg, cmd(regress OUTCOMEVAR displacement) familyp(displacement) subgroup(big) noresampling replace
assert _N==2
assert subgroup[1]==16777216 & subgroup[2]==16777217

* A float or double subgroup variable is allowed if its values are integers
sysuse auto, clear
gen sub_float = foreign
gen double sub_double = foreign
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) subgroup(foreign) reps(10) seed(20)
matrix A = r(table)
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) subgroup(sub_float) reps(10) seed(20)
assert mreldif(A,r(table))==0
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) subgroup(sub_double) reps(10) seed(20)
assert mreldif(A,r(table))==0

* The if clause for the subgroup is inserted in front of the options, not in front of a comma inside parentheses
sysuse auto, clear
gen t = _n
tsset t
wyoung mpg headroom, cmd(regress OUTCOMEVAR displacement L(0,1).length) familyp(displacement) subgroup(foreign) noresampling replace
assert model[1]=="regress mpg displacement L(0,1).length if foreign==0"
sysuse auto, clear
gen t = _n
tsset t
wyoung mpg headroom, cmd(regress OUTCOMEVAR displacement L(0,1).length, vce(hc2) level(90)) familyp(displacement) subgroup(foreign) noresampling replace
assert model[4]=="regress headroom displacement L(0,1).length if foreign==1, vce(hc2) level(90)"

* if expressions are not allowed with subgroup()
sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length if price<100") familyp(displacement) subgroup(foreign) reps(100) seed(20) replace
assert _rc==198
rcof noi wyoung, cmd(`" `""regress mpg displacement length, cluster(foreign)""' `""regress headroom displacement length, cluster(foreign)""' `""regress turn displacement length, cluster(foreign)""' "') cluster(foreign) familyp(displacement) subgroup(foreign) reps(10) seed(20) replace
assert _rc==198
rcof noi wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) subgroup(price) reps(100) seed(20) replace
assert _rc==2001

sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length, robust") familyp(displacement length) subgroup(foreign) reps(100) seed(20) replace
cf _all using "compare/subgroup2.dta"


*********************************************
* GitHub examples
*********************************************
sysuse auto.dta, clear
set seed 20
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(displacement) reps(100) replace
cf _all using "compare/gh_example1.dta"

sysuse auto.dta, clear
set seed 20
local yvars "mpg headroom turn"
wyoung `yvars', cmd(reg OUTCOMEVAR displacement length) familyp(displacement) subgroup(foreign) reps(100) replace
cf _all using "compare/gh_example2.dta"

sysuse auto.dta, clear
set seed 20
local yvars "mpg headroom turn"
wyoung `yvars', cmd(reg OUTCOMEVAR displacement length) familyp(displacement length) subgroup(foreign) reps(100) replace
cf _all using "compare/gh_example3.dta"

sysuse auto.dta, clear
set seed 20
local yvars "mpg headroom turn"
wyoung `yvars', cmd(reg OUTCOMEVAR displacement length) familyp(length+50*displacement) familypexp reps(100) replace
cf _all using "compare/gh_example4.dta"

*********************************************
* help file examples
*********************************************
sysuse auto.dta, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(displacement) reps(100) seed(20) replace
cf _all using "compare/hf_example1.dta"

sysuse auto.dta, clear
wyoung, cmd("regress mpg displacement length" "regress headroom displacement length" "regress turn displacement length") familyp(displacement) reps(100) seed(20)  replace
cf _all using "compare/hf_example2.dta"
 
sysuse auto.dta, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length, cluster(rep78)) cluster(rep78) familyp(displacement) reps(100) seed(20) replace force
keep k p*
ren p* newp*
merge 1:1 k using "compare/hf_example3.dta", assert(match) nogenerate
foreach v of varlist p* {
	assert abs(`v' - new`v')<0.000001
}

sysuse auto.dta, clear  
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(displacement) subgroup(foreign) reps(100) seed(20) replace
cf _all using "compare/hf_example4.dta"
  
sysuse auto.dta, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(displacement length) subgroup(foreign) reps(100) seed(20) replace
cf _all using "compare/hf_example5.dta"

sysuse auto.dta, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(length+50*displacement) familypexp reps(100) seed(20) replace
cf _all using "compare/hf_example6.dta"
  
sysuse auto.dta, clear
wyoung mpg rep78, cmd(regress OUTCOMEVAR displacement CONTROLVARS) familyp(displacement) controls("headroom" "turn") reps(100) seed(20) replace
cf _all using "compare/hf_example7.dta"

sysuse auto.dta, clear
wyoung, cmd("regress mpg displacement headroom" "regress rep78 displacement turn") familyp(displacement) reps(100) seed(20) replace
cf _all using "compare/hf_example7.dta"

sysuse auto.dta, clear
wyoung mpg rep78, cmd(regress OUTCOMEVAR displacement CONTROLVARS) familyp(displacement) controlsinteract("headroom" "turn") reps(100) seed(20) replace
cf _all using "compare/hf_example8.dta"

sysuse auto.dta, clear
wyoung, cmd("regress mpg displacement headroom" "regress rep78 displacement headroom" "regress mpg displacement turn"  "regress rep78 displacement turn") familyp(displacement) reps(100) seed(20) replace
cf _all using "compare/hf_example8.dta"

sysuse auto, clear
gen stratum = floor(mpg/11)
gen treat = foreign
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR treat) familyp(treat) permute(treat) strata(stratum) seed(20) replace
cf _all using "compare/hf_example9.dta"

cap program drop myshuffle
program define myshuffle
	syntax varname [, *]
	tempvar randsort shuffled n_init
	
	gen long `n_init' = _n
	gen double `randsort' = uniform()
	sort `randsort', stable
	gen `shuffled' = `varlist'[`n_init']
	drop `varlist'
	ren `shuffled' `varlist'
end 
sysuse auto, clear
gen treat = foreign
wyoung price headroom mpg, cmd(regress OUTCOMEVAR treat) familyp(treat) permute(treat) permuteprogram(myshuffle) seed(20) replace
cf _all using "compare/hf_example10.dta"

*********************************************
* Permute examples
*********************************************

sysuse auto, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(100) seed(20) permute(foreign) replace
cf _all using "compare/permute1.dta"

sysuse auto, clear
gen st = floor(mpg/11)
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(100) seed(20) permute(foreign) strata(st) replace
cf _all using "compare/permute2.dta"


* When cluster size=1, estimates are identical to non-cluster case
sysuse auto, clear
gen clusterid = _n
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(100) seed(20) permute(foreign) cluster(clusterid) replace
cf _all using "compare/permute1.dta"

sysuse auto, clear
gen clusterid = _n
gen st = floor(mpg/11)
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(100) seed(20) permute(foreign) cluster(clusterid) strata(st) replace
cf _all using "compare/permute2.dta"

* clustered standard errors example
sysuse auto, clear
expand 100
set seed 21
gen clvar = mod(_n,100)
bysort clvar: gen byte t = round(uniform()) if _n==1
by clvar: egen treat = mean(t)
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length treat, cluster(clvar)) cluster(clvar) permute(treat) familyp(treat) reps(100) seed(20) replace
ren p* p*_test
merge 1:1 k using "compare/permute3.dta", assert(match) nogenerate
foreach v in p pwyoung pbonf psidak {
	assert abs(`v'-`v'_test)<0.000001
}

* Generate error if treatment is not constant within a cluster
sysuse auto, clear
gen clusterid = mod(_n,10)
rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(100) seed(20) permute(foreign) cluster(clusterid) replace
assert _rc==9

* Two permutation variables with clustering. The check for constant treatment within clusters must not change the sort order of the data
sysuse auto, clear
gen clusterid = mod(_n,10)
bysort clusterid (make): gen byte t1 = foreign[1]
by clusterid: gen byte t2 = rep78[1]>3
sort price
gen long n0 = _n
wyoung mpg headroom, cmd(regress OUTCOMEVAR t1 t2 length) familyp(t1 t2) reps(10) seed(20) permute(t1 t2) cluster(clusterid)
assert n0==_n
assert "`: sortedby'"=="price"

* Generate error if the second permutation variable is not constant within a cluster
rcof noi wyoung mpg headroom, cmd(regress OUTCOMEVAR t1 foreign length) familyp(t1 foreign) reps(10) seed(20) permute(t1 foreign) cluster(clusterid)
assert _rc==9
assert n0==_n
assert "`: sortedby'"=="price"

* With force, treatment must still be constant among observations with a missing cluster ID
replace clusterid = . if clusterid<=5
qui sum t1 if mi(clusterid)
assert r(sd)>0
rcof noi wyoung mpg headroom, cmd(regress OUTCOMEVAR t1 t2 length) familyp(t1 t2) reps(10) seed(20) permute(t1 t2) cluster(clusterid)
assert _rc==459
rcof noi wyoung mpg headroom, cmd(regress OUTCOMEVAR t1 t2 length) familyp(t1 t2) reps(10) seed(20) permute(t1 t2) cluster(clusterid) force
assert _rc==9

sysuse auto, clear
gen clusterid = mod(_n,10)
bysort clusterid (make): gen byte t1 = foreign[1]
by clusterid: gen byte t2 = rep78[1]>3
sort price
gen long n0 = _n

* Same checks with strata
gen byte st = clusterid<5
wyoung mpg headroom, cmd(regress OUTCOMEVAR t1 t2 length) familyp(t1 t2) reps(10) seed(20) permute(t1 t2) cluster(clusterid) strata(st)
assert n0==_n
assert "`: sortedby'"=="price"


* Multiple strata and cluster variables when permuting: equivalent to a single variable that identifies the groups
sysuse auto, clear
gen byte s1 = mpg>20
gen byte s2 = _n>37
egen s12 = group(s1 s2)
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(20) seed(20) permute(foreign) strata(s12)
matrix A = r(table)
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(20) seed(20) permute(foreign) strata(s1 s2)
assert mreldif(A,r(table))==0

sysuse auto, clear
gen byte c1 = mod(_n,5)
gen byte c2 = mod(_n,2)
egen c12 = group(c1 c2)
bysort c12 (make): gen byte treat = foreign[1]
sort make
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR treat length) familyp(treat) reps(20) seed(20) permute(treat) cluster(c12)
matrix A = r(table)
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR treat length) familyp(treat) reps(20) seed(20) permute(treat) cluster(c1 c2)
assert mreldif(A,r(table))==0

* Only one cluster variable is allowed when bootstrapping
rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVAR treat length) familyp(treat) reps(20) seed(20) cluster(c1 c2)
assert _rc==103

* Two-way clustered standard errors, bootstrapping over one of the two cluster variables
rcof noi wyoung mpg headroom, cmd(reghdfe OUTCOMEVAR weight length, noabsorb vce(cluster turn trunk)) familyp(weight) reps(20) seed(20)
assert _rc==198
wyoung mpg headroom, cmd(reghdfe OUTCOMEVAR weight length, noabsorb vce(cluster turn trunk)) familyp(weight) reps(20) seed(20) cluster(trunk)
assert r(N_reps)==20

* Long names for permutation variables (32 characters is the maximum length of a variable name)
sysuse auto, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(10) seed(20) permute(foreign)
matrix A = r(table)
gen byte treatment_indicator_w_a_longname = foreign
assert strlen("treatment_indicator_w_a_longname")==32
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR treatment_indicator_w_a_longname length) familyp(treatment_indicator_w_a_longname) reps(10) seed(20) permute(treatment_indicator_w_a_longname)
assert mreldif(A,r(table))==0

* Resampling does not change the order of the variables in the dataset, so a range of variables can be specified in the model
sysuse auto, clear
gen byte treat = foreign
order treat, before(length)
wyoung mpg headroom, cmd(regress OUTCOMEVAR treat length) familyp(treat) permute(treat) reps(10) seed(20)
matrix A = r(table)
wyoung mpg headroom, cmd(regress OUTCOMEVAR treat-length) familyp(treat) permute(treat) reps(10) seed(20)
assert mreldif(A,r(table))==0

sysuse auto, clear
gen clid = mod(_n,15)
order clid, after(trunk)
wyoung mpg headroom, cmd(regress OUTCOMEVAR trunk clid weight) familyp(weight) cluster(clid) reps(10) seed(20)
matrix A = r(table)
wyoung mpg headroom, cmd(regress OUTCOMEVAR trunk-weight) familyp(weight) cluster(clid) reps(10) seed(20)
assert mreldif(A,r(table))==0

* String cluster variable
tostring clid, gen(clstr)
order clstr, after(trunk)
wyoung mpg headroom, cmd(regress OUTCOMEVAR trunk weight) familyp(weight) cluster(clstr) reps(10) seed(20)
assert r(N_reps)==10

* Custom program (replicates permute1 example)
cap program drop myshuffle
program define myshuffle

	syntax varname [, *]
	tempvar randsort shuffled n_init
	
	gen long `n_init' = _n
	gen double `randsort' = uniform()
	sort `randsort', stable
	gen `shuffled' = `varlist'[`n_init']
	
	drop `varlist'
	ren `shuffled' `varlist'	
end

sysuse auto, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(100) seed(20) permute(foreign) permuteprogram(myshuffle) replace
cf _all using "compare/permute1.dta"

* Irrelevant options are ok
sysuse auto, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(100) seed(20) permute(foreign) permuteprogram("myshuffle, options") replace
cf _all using "compare/permute1.dta"


* postresample() restores the panel sort order after assigning bootstrap IDs
clear
set seed 42
set obs 200
gen id = ceil(_n/10)
gen t = mod(_n-1,10)+1
gen x = rnormal()
gen y = rnormal()
xtset id t
gen double lagx = L.x
wyoung y, cmd(regress OUTCOMEVAR L.x) familyp(L.x) cluster(id) reps(10) seed(20) postresample(sort id t)
matrix A = r(table)
wyoung y, cmd(regress OUTCOMEVAR lagx) familyp(lagx) cluster(id) reps(10) seed(20)
assert mreldif(A,r(table))==0

* Run once per draw, after either shuffle and before fitting either model
cap program drop update_interaction
program define update_interaction
	syntax namelist(min=1 max=1), label(string)
	assert "`label'"=="two models"
	count if product!=foreign*length
	assert r(N)>0
	scalar `namelist' = `namelist' + 1
	replace product = foreign*length
end
sysuse auto, clear
gen double product = foreign*length
tempname calls
foreach method in default custom {
	local shuffle
	if "`method'"=="custom" local shuffle permuteprogram(myshuffle)
	local opts permute(foreign) reps(10) seed(20) `shuffle'
	scalar `calls' = 0
	wyoung, cmd("regress mpg foreign length product" "regress turn foreign length product") familyp(foreign) `opts' postres(update_interaction `calls', label("two models"))
	matrix A = r(table)
	assert `calls'==10
	assert product==foreign*length
	wyoung mpg turn, cmd(regress OUTCOMEVAR foreign length c.foreign#c.length) familyp(foreign) `opts'
	matrix B = r(table)
	assert A[1,"pwyoung"]==B[1,"pwyoung"] & A[2,"pwyoung"]==B[2,"pwyoung"]
}

* A failed command aborts with its original return code and restores the data
rcof noi wyoung mpg, cmd(regress OUTCOMEVAR length) familyp(length) reps(5) postresample(confirm variable absent_var)
assert _rc==111
assert _N==74
rcof noi wyoung mpg, cmd(regress OUTCOMEVAR length) familyp(length) noresampling postresample(sort length)
assert _rc==198

* Non-existant program produces error
sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(100) seed(20) permute(foreign) permuteprogram(myshuffle2) replace
assert _rc==199

* Options in permuteprogram() must follow a comma
sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(10) seed(20) permute(foreign) permuteprogram(myshuffle options)
assert _rc==198

* The default permutation program can be specified explicitly
sysuse auto, clear
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(100) seed(20) permute(foreign) permuteprogram(_wyoung_shuffle) replace
cf _all using "compare/permute1.dta"

* Not specifying permute() produces error
sysuse auto, clear
rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(100) seed(20) permuteprogram(myshuffle) replace
assert _rc==198

* Missing values produces error, unless force is specified
sysuse auto, clear
replace foreign = . in 5/10
rcof noi wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(5) seed(20) permute(foreign) 
assert _rc==416

wyoung mpg headroom turn, cmd(regress OUTCOMEVAR foreign length) familyp(foreign) reps(5) seed(20) permute(foreign) force

* Permuting a row vector (for dummy vars, can be done two different ways)
sysuse auto, clear
set seed 11
gen fvar = floor(uniform()*3)
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length i.fvar") familyp("1.fvar 2.fvar") reps(100) seed(20) permute(fvar) replace
cf _all using "compare/permute4.dta"

sysuse auto, clear
set seed 11
gen fvar = floor(uniform()*3)
gen treat1 = fvar==1
gen treat2 = fvar==2
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length treat1 treat2") familyp("treat1 treat2") reps(100) seed(20) permute(treat1 treat2) replace
ren p* p*_test
merge 1:1 k using "compare/permute4.dta", assert(match) nogenerate
foreach v in p pwyoung pbonf psidak {
	assert abs(`v'-`v'_test)<0.000001
}

******************************************************************************************************************************************
* Simulations (NSIM=1):
******************************************************************************************************************************************

local NSIM    = 1
local NBOOT   = 100

* Normal data
set seed 20
local num_obs = 100

qui forval s = 1/`NSIM' {

	drop _all
	set obs `num_obs'

	gen x = rnormal(0,5)
	
	qui forval x = 1/10 {
		
		gen e_`x' = rnormal(0,5)
		gen y_`x' = e_`x'
	}

	wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR x") familyp(x) singlestep replace
	compress	
}
keep k model outcome familyp p*
rename (p*) (new_p*)
merge 1:1 k model outcome familyp using "compare/example_normal.dta", assert(match) nogenerate
foreach v of varlist p* {
	assert abs(`v' - new_`v')<0.0000001
}

* Non-normal data
set seed 20
local num_obs = 10

qui forval s = 1/`NSIM' {

	drop _all
	set obs `num_obs'
	
	* Mean of lognormal distribution is sqrt(e)=sqrt(exp(1))
	forval y = 1/10 {
		gen y`y' = exp(rnormal(0,1)) - sqrt(exp(1))
	}
	
	gen byte dummy=1
	wyoung y*, reps(`NBOOT') cmd("_regress OUTCOMEVAR dummy, nocons") singlestep familyp(dummy) replace
	compress
}
keep k model outcome familyp p*
rename (p*) (new_p*)
merge 1:1 k model outcome familyp using "compare/example_nonnormal.dta", assert(match) nogenerate
foreach v of varlist p* {
	assert abs(`v' - new_`v')<0.0000001
}

* Correlated outcomes example
set seed 20
local num_obs = 100
local num_outcomes = 20
local beta = 0.05

qui forval s = 1/`NSIM' {

	drop _all
	set obs `num_obs'

	* Generate correlated variables
	local elist "e_1"
	matrix c = I(`num_outcomes')
	forval r = 2/`num_outcomes' {
		forval c = 1/`=`r'-1' {
			matrix c[`r',`c']=0.75
		}
		local elist "`elist' e_`r'"
	}
	mata: st_replacematrix("c", makesymmetric(st_matrix("c")))
	corr2data `elist', corr(c)
	
	gen x = rnormal(0,5)
	forval x = 1/`num_outcomes' {
		gen y_`x' = `beta'*x + e_`x'
	}

	wyoung y_*, reps(`NBOOT') cmd("_regress OUTCOMEVAR x") familyp(x) singlestep replace
	compress

}
keep k model outcome familyp p*
rename (p*) (new_p*)
merge 1:1 k model outcome familyp using "compare/example_correlated.dta", assert(match) nogenerate
foreach v of varlist p* {
	assert abs(`v' - new_`v')<0.0000001
}

* Subgroup example
set seed 20
local num_obs = 1000

qui forval s = 1/`NSIM' {

	drop _all
	set obs `num_obs'

	gen subgroup = mod(_n,10)+1
	
	gen x = rnormal(0,1)
	gen y = rnormal(0,1)
	
	wyoung , reps(`NBOOT') cmd("_regress y x if subgroup==1" "_regress y x if subgroup==2" "_regress y x if subgroup==3" "_regress y x if subgroup==4" "_regress y x if subgroup==5" "_regress y x if subgroup==6" "_regress y x if subgroup==7" "_regress y x if subgroup==8" "_regress y x if subgroup==9" "_regress y x if subgroup==10") familyp(x) singlestep replace
	
	compress
}
keep k model outcome familyp p*
rename (p*) (new_p*)
merge 1:1 k model outcome familyp using "compare/example_subgroup.dta", assert(match) nogenerate
foreach v of varlist p* {
	assert abs(`v' - new_`v')<0.0000001
}

*******************************
* Tied p-values must receive the same adjusted p-values
*******************************

* Two identical hypotheses
sysuse auto, clear
expand 2, gen(copy)
wyoung turn, cmd(regress OUTCOMEVAR displacement length) familyp(displacement) subgroup(copy) reps(200) seed(1) replace
assert _N==2
assert p[1]==p[2]
foreach v in pwyoung pbonf psidak {
	assert `v'[1]==`v'[2]
}
assert pwyoung>p

* Three identical hypotheses, with single-step values
sysuse auto, clear
expand 3
bysort make: gen byte copy = _n
wyoung turn, cmd(regress OUTCOMEVAR displacement length) familyp(displacement) subgroup(copy) reps(200) seed(1) singlestep replace
assert _N==3
assert p[1]==p[2] & p[2]==p[3]
foreach v in pwyoung pwyoung1 pbonf psidak {
	assert `v'[1]==`v'[2] & `v'[2]==`v'[3]
}
assert pwyoung==pwyoung1

*******************************
* Replications where a p-value cannot be calculated are dropped
*******************************

* No incomplete replications
sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) reps(50) seed(20)
assert r(N_reps)==50
assert r(N_misreps)==0

* noresampling does not return replication counts
sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) noresampling
assert mi(r(N_reps)) & mi(r(N_misreps))

* Rare treatment: the coefficient is omitted in some bootstrap samples. Compare to manual calculation
sysuse auto, clear
gen byte rare = _n<=2
regress mpg rare
local b = _b[rare]
local p = r(table)[4,1]
set seed 3
local n_complete = 0
local n_missing = 0
local counter = 0
forval i = 1/50 {
	preserve
	bsample
	qui regress mpg rare
	qui test rare == `b'
	if mi(r(p)) local ++n_missing
	else {
		local ++n_complete
		if float(r(p))<=float(`p') local ++counter
	}
	restore
}
assert `n_missing'>0 & `n_complete'>0

sysuse auto, clear
gen byte rare = _n<=2
wyoung mpg, cmd(regress OUTCOMEVAR rare) familyp(rare) reps(50) seed(3) replace
assert r(N_misreps)==`n_missing'
assert r(N_reps)==`n_complete'
assert abs(pwyoung - `counter'/`n_complete')<0.0000001

* Multiple hypotheses: a replication is dropped if any of its p-values is missing
sysuse auto, clear
gen byte rare = _n<=2
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR rare) familyp(rare) reps(50) seed(3) detail
assert r(N_misreps)==`n_missing'
assert r(N_reps)==`n_complete'

* Error if no replication is complete
cap program drop zeroshuffle
program define zeroshuffle
	syntax varname [, *]
	replace `varlist' = 0
end
sysuse auto, clear
rcof noi wyoung mpg headroom, cmd(regress OUTCOMEVAR foreign) familyp(foreign) permute(foreign) permuteprogram(zeroshuffle) reps(10) seed(20)
assert _rc==504


*******************************
* Tied p-values under permutation, and the eps() option
*******************************

* Four observations: the 6 distinct assignments yield only 3 distinct p-values, so ties are common. Results must not depend on the default storage type
clear
input x y
0 1
0 2
1 3
1 4
end
tempfile fourobs
save "`fourobs'"
foreach type in float double {
	set type `type'
	use "`fourobs'", clear
	wyoung y, cmd(regress OUTCOMEVAR x) familyp(x) permute(x) seed(42) reps(300) singlestep replace
	local pw_`type'  = pwyoung[1]
	local pw1_`type' = pwyoung1[1]
}
set type float
assert `pw_float'==`pw_double' & `pw1_float'==`pw1_double'
assert `pw_float'==`pw1_float'
* 2 of the 6 assignments (the observed one and its mirror image) reproduce the observed p-value
assert inrange(`pw_float', 0.25, 0.42)

* Identity permutation: every replication reproduces the observed assignment, so the adjusted p-value must equal 1
sysuse auto, clear
gen oid = _n
wyoung mpg, cmd(regress OUTCOMEVAR displacement) familyp(displacement) permute(displacement) strata(oid) reps(3) singlestep replace
assert pwyoung==1 & pwyoung1==1

* Identity permutation with random data and different estimators, including iterative ones and a nonlinear hypothesis
set seed 8
forval d = 1/20 {
	foreach m in regress robust logit poisson nonlinear {
		qui {
			clear
			set obs 40
			gen x = rnormal()
			gen z = rnormal()
			gen oid = _n
			if "`m'"=="logit"        gen y = runiform()<invlogit(0.5*x+0.3*z)
			else if "`m'"=="poisson" gen y = rpoisson(exp(0.3*x+0.2*z))
			else                     gen y = (1+3*runiform())*x + z + rnormal()

			local model "regress OUTCOMEVAR x z"
			local fam   "familyp(x)"
			if "`m'"=="robust"    local model "regress OUTCOMEVAR x z, vce(robust)"
			if "`m'"=="logit"     local model "logit OUTCOMEVAR x z"
			if "`m'"=="poisson"   local model "poisson OUTCOMEVAR x z"
			if "`m'"=="nonlinear" local fam   "familyp(_b[x]*_b[z]) familypexp"

			wyoung y, cmd(`model') `fam' permute(x z) strata(oid) reps(2) singlestep replace
			assert pwyoung==1 & pwyoung1==1
		}
	}
}

* The tolerance is relative: distinct small p-values are not counted as ties, even when they differ by far less than eps()
* The program -nudge- adds noise to x, so that every replication yields the same p-value, which is tiny but larger than the observed one
cap program drop nudge
program define nudge
	syntax varname [, *]
	replace `varlist' = `varlist' + 0.5*w
end
clear
set seed 5
set obs 30
gen double x = rnormal()
gen double w = rnormal()
gen double y = x + 0.1*rnormal()
regress y x
lincom x
local p = r(p)
preserve
nudge x
regress y x
test x == 0
local pstar = r(p)
restore
assert `pstar' > `p'*(1+1e-7)
assert `pstar' - `p' < 1e-7

preserve
wyoung y, cmd(regress OUTCOMEVAR x) familyp(x) permute(x) permuteprogram(nudge) reps(5) singlestep replace
assert pwyoung==0 & pwyoung1==0
restore

* eps(0) performs a strict comparison
preserve
wyoung y, cmd(regress OUTCOMEVAR x) familyp(x) permute(x) permuteprogram(nudge) reps(5) eps(0) singlestep replace
assert pwyoung==0 & pwyoung1==0
restore

* A sufficiently large eps() counts these replications as ties (syntax 1 and syntax 2)
local eps = 2*`pstar'/`p'
preserve
wyoung y, cmd(regress OUTCOMEVAR x) familyp(x) permute(x) permuteprogram(nudge) reps(5) eps(`eps') singlestep replace
assert pwyoung==1 & pwyoung1==1
restore
preserve
wyoung, cmd("regress y x") familyp(x) permute(x) permuteprogram(nudge) reps(5) eps(`eps') singlestep replace
assert pwyoung==1 & pwyoung1==1
restore

* eps() must be greater than or equal to zero
rcof noi wyoung y, cmd(regress OUTCOMEVAR x) familyp(x) permute(x) reps(5) eps(-1)
assert _rc==198
rcof noi wyoung, cmd("regress y x") familyp(x) permute(x) reps(5) eps(-1)
assert _rc==198
rcof noi wyoung y, cmd(regress OUTCOMEVAR x) familyp(x) permute(x) reps(5) eps(.)
assert _rc==198

* eps() has no effect on a bootstrap with continuous outcomes
sysuse auto, clear
wyoung mpg headroom turn, cmd("regress OUTCOMEVAR displacement length") familyp(displacement) reps(100) seed(20) eps(0) replace
cf _all using "compare/examp1.dta"


*******************************
* Stored results
*******************************

* Rows of r(table) are labeled outcome:familyp. e() is cleared
sysuse auto, clear
wyoung mpg headroom, cmd(regress OUTCOMEVAR displacement length) familyp(displacement length) reps(5) seed(20)
matrix A = r(table)
assert "`: rowfullnames A'"=="mpg:displacement headroom:displacement mpg:length headroom:length"
assert "`: colnames A'"=="coef stderr p pwyoung pbonf psidak"
assert "`e(cmd)'"==""
assert "`r(cmd)'"=="wyoung"

* An expression in familyp() is not a valid row name
wyoung mpg headroom, cmd(regress OUTCOMEVAR displacement length) familyp(_b[displacement] + _b[length]) familypexp reps(5) seed(20)
matrix A = r(table)
assert "`: rowfullnames A'"=="mpg:r1 headroom:r2"


*******************************
* Compare Bonferroni-Holm, Bonferroni, and Sidak p-values to those reported by -test- and -testnl-
*******************************

* Both Sidak adjustments must equal 1 even when the preceding adjusted p-value is smaller
clear
input x y z
-1 1 2
-1 2 3
 1 1 5
 1 2 1
end
wyoung z y, cmd(regress OUTCOMEVAR x) familyp(x) singlestep noresampling replace
assert psidak[1]<1 & p[2]==1
assert psidak[2]==1 & psidak1[2]==1

* One model, four coefficients
sysuse auto, clear
regress mpg displacement length weight headroom
foreach m in holm bonferroni sidak {
	qui test (displacement) (length) (weight) (headroom), mtest(`m')
	matrix T_`m' = r(mtest)
}
wyoung mpg, cmd(regress OUTCOMEVAR displacement length weight headroom) familyp(displacement length weight headroom) noresampling singlestep replace
assert _N==4
forval k = 1/4 {
	assert reldif(p[`k'],       T_holm[`k',3])<1e-8
	assert reldif(pbonf[`k'],   T_holm[`k',4])<1e-8
	assert reldif(pbonf1[`k'],  T_bonferroni[`k',4])<1e-8
	assert reldif(psidak1[`k'], T_sidak[`k',4])<1e-8
}

* Three outcomes: -mvreg- yields the same estimates as three separate regressions
sysuse auto, clear
mvreg mpg headroom turn = displacement length
foreach m in holm bonferroni sidak {
	qui test ([mpg]displacement) ([headroom]displacement) ([turn]displacement), mtest(`m')
	matrix T_`m' = r(mtest)
}
wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(displacement) noresampling singlestep replace
assert _N==3
forval k = 1/3 {
	assert reldif(p[`k'],       T_holm[`k',3])<1e-8
	assert reldif(pbonf[`k'],   T_holm[`k',4])<1e-8
	assert reldif(pbonf1[`k'],  T_bonferroni[`k',4])<1e-8
	assert reldif(psidak1[`k'], T_sidak[`k',4])<1e-8
}

* Three nonlinear hypotheses
sysuse auto, clear
regress mpg displacement length weight
foreach m in holm bonferroni sidak {
	qui testnl (_b[displacement]*_b[length]=0) (_b[weight]^2=0) (_b[length]*_b[weight]=0), mtest(`m')
	matrix T_`m' = r(mtest)
}
local model "regress mpg displacement length weight"
wyoung, cmd("`model'" "`model'" "`model'") familyp("_b[displacement]*_b[length]" "_b[weight]^2" "_b[length]*_b[weight]") familypexp noresampling singlestep replace
assert _N==3
forval k = 1/3 {
	assert reldif(p[`k'],       T_holm[`k',3])<1e-8
	assert reldif(pbonf[`k'],   T_holm[`k',4])<1e-8
	assert reldif(pbonf1[`k'],  T_bonferroni[`k',4])<1e-8
	assert reldif(psidak1[`k'], T_sidak[`k',4])<1e-8
}

/* EXAMPLE SHUFFLES (QC code for the _wyoung_shuffle program defined in wyoung.ado)

* Simple shuffle
set seed 21
qui forval x = 1/100 {
	noi di "`x'"
	set seed `x'
sysuse auto, clear
label drop origin
gen cluster = floor(mpg/5)
gen strata = floor(mod(_n,7))
drop price-gear_ratio
gen foreign0 = foreign

_wyoung_shuffle foreign
egen sum1 = sum(foreign0)
egen sum2 = sum(foreign)
assert sum1==sum2
drop sum* foreign
gen foreign = foreign0


* Stratified shuffle
_wyoung_shuffle foreign, strata(strata)
sort strata
by strata: egen sum1 = sum(foreign0)
by strata: egen sum2 = sum(foreign)
assert sum1==sum2
drop sum* strata foreign foreign0

* Cluster shuffle
bysort cluster: gen byte t = round(uniform()) if _n==1
by cluster: egen foreigncl = mean(t)
gen foreigncl0 = foreigncl
drop t
preserve

_wyoung_shuffle foreigncl, cluster(cluster)
bysort cluster: keep if _n==1
egen sum1 = sum(foreigncl0)
egen sum2 = sum(foreigncl)
assert sum1==sum2
drop sum*
restore

* Stratified clustered shuffle
bysort cluster: gen byte t = round(uniform()) if _n==1
by cluster: egen stratacl = mean(t)
drop t
_wyoung_shuffle foreigncl, cluster(cluster) strata(stratacl)
bysort cluster: keep if _n==1
bysort stratacl: egen sum1 = sum(foreigncl0)
bysort stratacl: egen sum2 = sum(foreigncl)
assert sum1==sum2
	}
*/

** EOF
