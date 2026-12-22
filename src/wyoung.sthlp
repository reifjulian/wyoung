{smcl}
help {hi:wyoung}
{hline}
{title:Title}

{p 4 4 2}{cmd:wyoung} {hline 2} Control the family-wise error rate when performing multiple hypothesis tests.


{title:Syntax}

{p 4 8 2}Syntax 1: multiple hypothesis testing {hline 2} one model with multiple outcomes

{p 8 14 2}{cmd:wyoung} {help varlist:varlist}, {cmd:cmd(}{it:model}{cmd:)} {cmd:familyp(}{help varlist:varlist}{cmd:)}
[{cmd:subgroup(}{help varname:varname}{cmd:)} {cmd:controls(}"{help varlist:varlist1}" ["{help varlist:varlist2}" ...]{cmd:)}
{cmd:controlsinteract(}"{help varlist:varlist1}" ["{help varlist:varlist2}" ...]{cmd:)}
{cmdab:r:eps(}{it:#}{cmd:)} {cmd:seed(}{it:#}{cmd:)} 
{cmd:permute(}{help varlist:varlist}{cmd:)} {cmdab:permutep:rogram(}{it:pgmname [, options]}{cmd:)}
{cmdab:postres:ample(}{it:command}{cmd:)}
{cmd:strata(}{help varlist:varlist}{cmd:)} {cmd:cluster(}{help varlist:varlist}{cmd:)}
{cmd:force} {cmdab:single:step} {cmd:detail} {cmd:noresampling} {cmd:familypexp} {cmd:eps(}{it:#}{cmd:)} {cmd:replace}]

{p 4 8 2}Syntax 2: multiple hypothesis testing {hline 2} more general but lengthier syntax for specifying different models with multiple outcomes

{p 8 14 2}{cmd:wyoung}, {cmd:cmd("}{it:model1}{cmd:"} [{cmd:"}{it:model2}{cmd:"} ...]{cmd:)} {cmd:familyp("}{it:varname1}{cmd:"} [{cmd:"}{it:varname2}{cmd:"} ...]{cmd:)}
[{cmdab:r:eps(}{it:#}{cmd:)} {cmd:seed(}{it:#}{cmd:)} 
{cmd:permute(}{help varlist:varlist}{cmd:)} {cmdab:permutep:rogram(}{it:pgmname [, options]}{cmd:)}
{cmdab:postres:ample(}{it:command}{cmd:)}
{cmd:strata(}{help varlist:varlist}{cmd:)} {cmd:cluster(}{help varlist:varlist}{cmd:)}
{cmd:force} {cmdab:single:step} {cmd:detail} {cmd:noresampling} {cmd:familypexp} {cmd:eps(}{it:#}{cmd:)} {cmd:replace}]


{title:Options}

{p 4 8 2}
{cmd:cmd(}{cmd:)}, {cmd:familyp(}{cmd:)}, {cmd:subgroup(}{cmd:)}, {cmd:controls(}{cmd:)}, {cmd:controlsinteract(}{cmd:)}

{p 8 8 2} Syntax 1: one model with multiple outcomes (see example 1 below)

{p 12 12 2}
{cmd:cmd(}{it:model}{cmd:)} specifies a single model with the multiple outcomes {help varlist:varlist}. The outcome (dependent) variable is indicated in {it:model} by "OUTCOMEVAR" (upper case).
{cmd:wyoung} will estimate multiple outcome specifications by substituting each variable from {help varlist:varlist} into "OUTCOMEVAR".

{p 12 12 2}
{cmd:familyp(}{help varlist:varlist}{cmd:)} instructs {cmd:wyoung} to calculate adjusted {it:p}-values for the null hypotheses that the coefficients of {it: varlist} are equal to 0.

{p 12 12 2}
{cmd:subgroup(}{help varname:varname}{cmd:)} specifies an integer variable identifying subgroups. 
If {cmd:subgroup()} is specified, {cmd:wyoung} will estimate models separately for each subgroup. 
By default, {cmd:wyoung} resamples within each subgroup.
If clusters span multiple subgroups, this default would split clusters, so you must specify
{cmd:strata()} explicitly when bootstrapping or permuting.
To resample whole clusters without stratification, first run {cmd:generate byte one = 1}
and specify {cmd:strata(one)}.
See example 4 below.

{p 12 12 2}
{cmd:controls(}"{help varlist:varlist1}" ["{help varlist:varlist2}" ...]{cmd:)} lets you specify different controls for each outcome.
The control variables are indicated in {it:model} by "CONTROLVARS" (upper case).
For the first outcome variable, {cmd:wyoung} will substitute {it:varlist1} into "CONTROLVARS", for the second outcome it will
substitute {it:varlist2}, and so on. See example 7 below.

{p 12 12 2}
{cmd:controlsinteract(}"{help varlist:varlist1}" ["{help varlist:varlist2}" ...]{cmd:)} is an alternative to {cmd:controls()} that 
estimates the model separately for all pairwise combinations of outcome variables and specified controls.
Each set of controls will be substituted into "CONTROLVARS" as specified in {it:model}.
Specifying {it:N} different sets of controls ({it:varlist1}, {it:varlist2}, ..., {it:varlistN}) will multiply 
the number of hypotheses being tested by {it:N}. See example 8 below.

{p 8 8 2} Syntax 2: different models with multiple outcomes (see example 2 below)

{p 12 12 2}
{cmd:cmd("}{it:model1}{cmd:"} [{cmd:"}{it:model2}{cmd:"} ...]{cmd:)} specifies a list of models. 

{p 12 12 2}
{cmd:familyp("}{it:varname1}{cmd:"} [{cmd:"}{it:varname2}{cmd:"} ...]{cmd:)} instructs {cmd:wyoung} to calculate adjusted {it:p}-values for the null hypotheses that the coefficient of {it: varname1} is equal to 0 in {it: model1}, the coefficient of {it: varname2} is equal to 0 in {it: model2}, etc.
If only one {it:varname} is specified, {cmd:wyoung} applies it to all {it:model}s.

{p 4 8 2}
{cmdab:r:eps(}{it:#}{cmd:)} perform # bootstraps/permutations for resampling; default is {cmd:reps(100)}.
If a {it:p}-value cannot be calculated in a replication (for example, because the coefficient is omitted from the model in that sample), then {cmd:wyoung} issues a warning, drops that replication, 
and calculates the Westfall-Young adjusted {it:p}-values using the complete replications only.

{p 4 8 2}
{cmd:seed(}{it:#}{cmd:)} sets the random-number seed. Specifying this option is equivalent to typing the following command prior to calling {cmd:wyoung}:

{phang2}
{cmd:. set seed} {it:#}

{p 4 8 2}
{cmd:strata(}{help varlist:varlist}{cmd:)} specifies variables that identify strata. If {cmd:strata()} is specified, bootstrap/permutation samples are selected within each stratum.
Missing values are not allowed during resampling unless {cmd:force} is specified.

{p 4 8 2}
{cmd:cluster(}{help varlist:varlist}{cmd:)} specifies variables that identify clusters.  
Each cluster is resampled as a unit. When {cmd:strata()} is specified, observations
belong to the same cluster only if they share both the same stratum and the same cluster ID.
This option is required if {it:model} includes clustered standard errors, unless {cmd:force} is specified.
Only one variable may be specified when bootstrapping.
Missing values are not allowed during resampling unless {cmd:force} is specified.
See example 3 below and the note on bootstrap cluster IDs under Remarks.

{p 4 8 2}
{cmd:permute(}{help varlist:varlist}{cmd:)} instructs {cmd:wyoung} to permute (rerandomize) {it:varlist} instead of drawing a bootstrap sample.
When {it:varlist} includes more than one variable, those variables are permuted jointly, preserving their relations to each other.
{it:varlist} is not permitted to include missing values, unless {cmd:force} is specified.
If {cmd:strata()} is specified, {it:varlist} is permuted within strata.
If {cmd:cluster()} is specified, permutations are performed treating each cluster as one unit.

{p 4 8 2}
{cmdab:permutep:rogram(}{it:pgmname [, options]}{cmd:)} instructs {cmd:wyoung} to perform permutations by calling {it:pgmname}, 
with the {it:varlist} contents of {cmd:permute(}{it:varlist}{cmd:)} passed as the first argument and {it: options} passed as options (see example 10 below).
By default, {cmd:strata()} and {cmd:cluster()} are also passed as options to {it:pgmname} if they were specified. 
As an example, suppose you have a program that accepts a custom string option, shuffles multiple permuted variables, and supports stratification and clustering. 
Specify your command and your custom option with the code {cmd:permuteprogram(myprogram, option1("myoption"))}.
In your program, parse the inputs using the {help syntax:syntax} command:

{p 12 12 2} {cmd:. syntax varlist [, strata(varlist) cluster(varlist) option1(string)]}

{p 4 8 2}
{cmdab:postres:ample(}{it:command}{cmd:)} instructs {cmd:wyoung} to run {it:command} after
each bootstrap draw or permutation and before estimating the models.
If your data are {cmd:xtset id t} and your model includes lag operators, specify
{cmd:postresample(sort id t)} to restore the panel and time order after each resample.
This option cannot be combined with {cmd:noresampling}.

{p 4 8 2}
{cmd:force} issues a warning instead of an error when a model uses clustered standard errors
without a corresponding {cmd:cluster()} option or when variables specified in {cmd:permute()},
{cmd:cluster()}, or {cmd:strata()} contain missing values.
Missing cluster or stratum IDs can cause the original estimation sample and the resampling
sample to differ. For example, a bootstrap draw can assign a new cluster ID to observations
excluded from the original regression because their cluster ID was missing.

{p 4 8 2}
{cmdab:single:step} computes the single-step adjusted {it:p}-value in addition to the step-down value. Resampling-based single-step methods often control type III (sign) error rates. Whether their
step-down counterparts also control the type III error rate is unknown (Westfall and Young 1993, p. 51).

{p 4 8 2}
{cmd:detail} produces sample size statistics for the bootstrap/permutation samples.

{p 4 8 2}
{cmd:noresampling} computes only the Bonferroni-Holm and Sidak-Holm adjusted {it:p}-values (very fast).

{p 4 8 2}
{cmd:familypexp} indicates that you are providing {cmd:familyp(}{help exp:exp}{cmd:)} instead of {cmd:familyp(}{help varlist:varlist}{cmd:)} when employing Syntax 1, where {help exp:exp} specifies a coefficient or combination of coefficients.
{help exp:exp} follows the syntax of {help lincom:lincom} and {help nlcom:nlcom} and must not contain an equal sign.
If employing Syntax 2, then {cmd:familypexp} indicates that 
you are providing {cmd:familyp("}{it:exp1}{cmd:"} [{cmd:"}{it:exp2}{cmd:"} ...]{cmd:)} instead of {cmd:familyp("}{it:varname1}{cmd:"} [{cmd:"}{it:varname2}{cmd:"} ...]{cmd:)}.
Specifying {cmd:familypexp} increases the set of possible hypothesis tests, but may cause {cmd:wyoung} to produce less helpful error messages when you make a syntax mistake.

{p 4 8 2}
{cmd:eps(}{it:#}{cmd:)} specifies the numerical tolerance for testing whether a resampled {it:p}-value is less than or equal to the observed {it:p}-value.
The comparison is considered true if the resampled {it:p}-value is less than or equal to the observed {it:p}-value multiplied by (1 + {it:#}).
The tolerance ensures that a resample that reproduces the original estimate, such as a permutation that returns the original treatment assignment, is counted as a tie despite rounding error.
The default is {cmd:eps(1e-7)}. You will not have to specify {cmd:eps()} under normal circumstances.

{p 4 8 2}
{cmd:replace} replaces data in memory with {cmd:wyoung} results.


{title:Description}

{p 4 4 2}{cmd:wyoung} controls the family-wise error rate using the free step-down resampling methodology of Westfall and Young (1993). 
This method leverages resampling techniques, such as bootstrapping (sampling with replacement) or permutation (shuffling), to adjust the standard {it:p}-values obtained from model estimation. 
It also computes the Bonferroni-Holm and Sidak-Holm adjusted {it:p}-values.

{p 4 4 2}{cmd:wyoung} requires Stata version 16 or later.

{p 4 4 2}The family-wise error rate (FWER) is the probability of rejecting at least one true null hypothesis---commonly referred to as making a "false discovery"---within a "family" of hypotheses. 
A procedure is said to provide {it:strong control} of the FWER if it maintains the error rate at or below a specified level regardless of which or how many of the hypotheses are true.
In contrast, {it:weak control} of the FWER applies only under the assumption that all hypotheses are true, i.e., when the complete null hypothesis holds.

{p 4 4 2}With valid resampling, the Westfall-Young algorithm provides strong control of the FWER under the condition of subset pivotality, a multivariate generalization of pivotality.
Subset pivotality requires that the joint distribution of the {it:p}-values for any subset of true null hypotheses be unaffected by whether the remaining hypotheses are true or false.
This condition is satisfied in many settings, including tests of linear restrictions on coefficients in a general multivariate regression model with possibly non-normal or heteroskedastic errors, provided that the error distribution does not depend on the regression coefficients.


{title:Methods and formulas}

{p 4 4 2}The free step-down resampling method implemented in {cmd:wyoung} follows Algorithm 2.8 of Westfall and Young (1993). 
The single-step resampling method, available via the {cmd:singlestep} option, follows Algorithm 2.5 of Westfall and Young (1993). 
Detailed documentation, including simulation results, can be found online at {browse "https://reifjulian.github.io/wyoung/documentation/wyoung.pdf":https://reifjulian.github.io/wyoung/documentation/wyoung.pdf}.

{p 4 4 2}The Bonferroni-Holm and Sidak-Holm step-down {it:p}-values are calculated as follows. Sort the {it:J} unadjusted {it:p}-values so that {it:p(1)<=p(2)<=...<=p(J)}. 
The Bonferroni-Holm adjusted {it:p}-values are calculated as {p(1)*J, max[p(1)*J,p(2)*(J-1)],..., max[p(1)*J,p(2)*(J-1),...,p(J)]}. 
The Sidak-Holm adjusted {it:p}-values are calculated as {1-(1-p(1))^J, max[1-(1-p(1))^J,1-(1-p(2))^(J-1)],..., max[1-(1-p(1))^J,...,p(J)]}.
If the calculation yields a value larger than 1, then the adjusted {it:p}-value is set equal to 1.

{p 4 4 2}Following estimation of a model, {cmd:wyoung} obtains unadjusted {it:p}-values using {help lincom:lincom}.
If the hypothesis is nonlinear, {cmd:wyoung} uses {help nlcom:nlcom}.


{title:Remarks}

{p 4 4 2}The {cmd:cmd(}{cmd:)} option supports compound double quotes when employing Syntax 2. In this case,
the user should specify the list of models as 
{cmd:cmd(`" `"}{it:model1}{cmd:"'} [{cmd:`"}{it:model2}{cmd:"'} ...]{cmd: "')}.

{p 4 4 2}The {cmd:cmd(}{cmd:)} option allows the user to specify different estimation samples for each model when employing Syntax 2. 
When specifying different samples, you may want to appropriately specify {cmd:strata(}{help varlist:varlist}{cmd:)} to ensure balanced sample
sizes across bootstraps/permutations.

{p 4 4 2}When using factor variables, specify the base category explicitly if the hypothesis depends on it.
For example, to compare category 2 with category 0, specify
{cmd:cmd(regress OUTCOMEVAR ib0.group) familyp(2.group)} instead of
{cmd:cmd(regress OUTCOMEVAR i.group) familyp(2.group)}.
With {cmd:i.group}, the default base category can change across resamples.
Even with {cmd:ib0.group}, if either category is absent from a resample, the intended
comparison cannot be estimated. Stata may still report a coefficient for {cmd:2.group}
that represents a different comparison.

{p 4 4 2}In each bootstrap sample, {cmd:wyoung} replaces the cluster IDs to distinguish repeated draws of the same cluster.
If you also use the original cluster ID in an {cmd:if} condition, as a regressor, or in {cmd:subgroup()},
first run {cmd:clonevar boot_id = id}. Use {cmd:cluster(boot_id)} in {cmd:wyoung}
and {cmd:vce(cluster boot_id)} in the model, keeping {cmd:id} for other uses.


{title:Citation}

{p 4 4 2}{cmd:wyoung} is not an official Stata command. It is a free contribution to the research community. You may cite it as:

{p 8 8 2}Jones, D., D. Molitor, and J. Reif. 2019. "What Do Workplace Wellness Programs Do? Evidence from the Illinois Workplace Wellness Study." {it:Quarterly Journal of Economics}, November 2019, 134(4): 1747-1791.


{title:Examples}

{p 4 4 2}1. Test whether the outcome variables {it:mpg}, {it:headroom}, or {it:turn} are significantly associated with {it:displacement}, conditional on {it:length} (3 hypotheses). 

{col 8}{cmd:. {stata sysuse auto.dta, clear}}

{col 8}{cmd:. {stata wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(displacement) reps(100) seed(20)}}

{p 4 4 2}2. Identical to example 1, but employs Syntax 2.

{col 8}{cmd:. {stata wyoung, cmd("regress mpg displacement length" "regress headroom displacement length" "regress turn displacement length") familyp(displacement) reps(100) seed(20)}}

{p 4 4 2}3. Employ clustered standard errors.

{col 8}{cmd:. {stata wyoung mpg headroom trunk, cmd(regress OUTCOMEVAR displacement length, cluster(turn)) cluster(turn) familyp(displacement) reps(100) seed(20)}}

{p 4 4 2}4. Estimate models separately for the two subgroups defined by {it:foreign} (3 X 2 = 6 hypotheses).

{col 8}{cmd:. {stata wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(displacement) subgroup(foreign) reps(100) seed(20)}}

{p 4 4 2}5. Estimate models separately for the two subgroups defined by {it:foreign}, and also calculate adjusted {it:p}-values for {it:length} (3 X 2 X 2 = 12 hypotheses).

{col 8}{cmd:. {stata wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(displacement length) subgroup(foreign) reps(100) seed(20)}}

{p 4 4 2}6. Test the linear restriction {it:_b[length] + 50*_b[displacement] = 0} (3 hypotheses).

{col 8}{cmd:. {stata wyoung mpg headroom turn, cmd(regress OUTCOMEVAR displacement length) familyp(length+50*displacement) familypexp reps(100) seed(20)}}

{p 4 4 2}7. Estimate a model that uses different controls for two different outcomes (2 hypotheses).

{col 8}Syntax 1:
{col 8}{cmd:. {stata wyoung mpg rep78, cmd(regress OUTCOMEVAR displacement CONTROLVARS) familyp(displacement) controls("headroom" "turn") reps(100) seed(20)}}

{col 8}Syntax 2 (identical output):
{col 8}{cmd:. {stata wyoung, cmd("regress mpg displacement headroom" "regress rep78 displacement turn") familyp(displacement) reps(100) seed(20)}}

{p 4 4 2}8. Estimate a model that interacts two different sets of controls with two different outcomes (4 hypotheses).

{col 8}Syntax 1:
{col 8}{cmd:. {stata wyoung mpg rep78, cmd(regress OUTCOMEVAR displacement CONTROLVARS) familyp(displacement) controlsinteract("headroom" "turn") reps(100) seed(20)}}

{col 8}Syntax 2 (identical output):
{col 8}{cmd:. {stata wyoung, cmd("regress mpg displacement headroom" "regress rep78 displacement headroom" "regress mpg displacement turn"  "regress rep78 displacement turn") familyp(displacement) reps(100) seed(20)}}

{p 4 4 2}9. Perform the Westfall-Young adjustment using permutation within strata (3 hypotheses).

{col 8}{cmd:. {stata sysuse auto, clear}}

{col 8}{cmd:. {stata gen stratum = floor(mpg/11)}}

{col 8}{cmd:. {stata gen treat = foreign}}

{col 8}{cmd:. {stata wyoung mpg headroom turn, cmd(regress OUTCOMEVAR treat) familyp(treat) permute(treat) strata(stratum) seed(20)}}

{p 4 4 2}10. Perform the Westfall-Young adjustment using permutation with a customized assignment program designed to shuffle one variable (3 hypotheses).

{col 8}{cmd: {stata program define myshuffle}}

{col 8}{cmd:     {stata syntax varname [, *]}}

{col 8}{cmd:     {stata tempvar n_init randsort shuffled}}

{col 8}{cmd:     {stata gen long `n_init' = _n}}

{col 8}{cmd:     {stata gen double `randsort' = uniform()}}

{col 8}{cmd:     {stata sort `randsort', stable}}

{col 8}{cmd:     {stata gen `shuffled' = `varlist'[`n_init']}}

{col 8}{cmd:     {stata replace `varlist' = `shuffled'}}

{col 8}{cmd: {stata end }}

{col 8}{cmd:. {stata sysuse auto, clear}}

{col 8}{cmd:. {stata gen treat = foreign}}

{col 8}{cmd:. {stata wyoung price headroom mpg, cmd(regress OUTCOMEVAR treat) familyp(treat) permute(treat) permuteprogram(myshuffle) seed(20)}}


{title:Stored results}

{p 4 4 2}Specifying the {cmd: replace} option will replace data in memory with {cmd:wyoung} results.
In addition, {cmd: wyoung} stores the following in {cmd: r()}:

{p 4 4 2}Scalars

{p 8 8 2}{cmd:r(N_reps)}    {space 2} number of complete replications

{p 8 8 2}{cmd:r(N_misreps)} {space 0} number of incomplete replications (dropped)

{p 4 4 2}Macros

{p 8 8 2}{cmd:r(cmd)}     {space 5} {cmd:wyoung}

{p 8 8 2}{cmd:r(cmdline)} {space 1} command as typed

{p 4 4 2}Matrices

{p 8 8 2}{cmd:r(table)}   {space 3}   matrix of results


{title:References}

{p 4 4 2}Jones, D., D. Molitor, and J. Reif. "What Do Workplace Wellness Programs Do? Evidence from the Illinois Workplace Wellness Study." {it:Quarterly Journal of Economics}, November 2019, 134(4): 1747-1791. 
Available from: {browse "https://julianreif.com/research/reif.qje.2019.wellness.pdf":https://julianreif.com/research/reif.qje.2019.wellness.pdf}.

{p 4 4 2}Westfall, P., and S. Young. 1993. {it:Resampling-based Multiple Testing: Examples and Methods for p-value Adjustment.} John Wiley & Sons, Inc.


{title:Author}

{p 4 4 2}Julian Reif, University of Illinois

{p 4 4 2}jreif@illinois.edu


{title:Also see}

{p 4 4 2}
{help test:test}, 
{help testnl:testnl}, 
{help pwcompare:pwcompare}


