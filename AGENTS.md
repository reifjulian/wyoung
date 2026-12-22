# AGENTS.md

This file provides guidance to AI coding agents when working with code in this repository.

## Git commits

Never create a git commit without explicit user permission — even in auto mode. Always wait for the user to ask before committing.

Do not add `Co-authored-by` trailers or sign yourself as a coauthor in commit messages.

## Project Overview

**wyoung** is a Stata command (`.ado` file) that controls the family-wise error rate (FWER) when performing multiple hypothesis tests, using the free step-down resampling methodology of Westfall and Young (1993). It also computes Bonferroni-Holm and Sidak-Holm adjusted p-values. Current version: 2.1.

## Running Tests

Tests are run by executing `wyoung_tests.do` in Stata batch mode, with `test/` as the working directory. The suite takes several minutes and requires the community-contributed commands `reghdfe` and `ivreg2`, plus internet access for `webuse`.

Output is written to `test/wyoung_tests.log`. The test suite uses Stata's `cscript` framework and validates results against reference datasets in `test/compare/` using the `cf` (compare files) command. Error cases are tested with `rcof` (return code of). Do not edit `wyoung_tests.do` while it is running: Stata reads do-files incrementally.

## Running Simulations

Simulations are run by executing `wyoung_simulations.do` in Stata batch mode, with `documentation/simulations/` as the working directory. They require the community-contributed commands `dobatch` and `texsave`.

- `wyoung_simulations.do` is the master script. It uses `dobatch` to launch many Stata jobs in parallel, waits for them with `dobatch_wait`, combines their output, and builds the tables. The full run (2,000 simulations of 1,000 replications for each scenario) is long and intended for a multi-processor server.
- `wyoung_simulations_batch.do` runs one batch of simulations for one scenario. Each batch uses the same seed and its own random-number stream (`set rng mt64s`, `set rngstream`), so results are reproducible and do not depend on the order in which batches run. They do depend on the `NSIM` and `NBATCH` settings in the master script.

Simulations test 11 scenarios (normal, subgroup, lognormal, correlated, cluster, lincom, nlcom, multiplefamilyp, permute, permutestrata, permutecluster) and output results to `documentation/simulations/output/` and `documentation/simulations/tables/`. Intermediate batch output and logs are written to `output/batches/` and `output/logs/`, which are git-ignored.

## Repository Structure

- `src/wyoung.ado` - Main command implementation (~900 lines, 4 Stata programs)
- `src/wyoung.sthlp` - Stata help file (SMCL format)
- `test/wyoung_tests.do` - Comprehensive test suite
- `test/compare/` - Reference datasets for test validation
- `documentation/` - LaTeX source and PDF documentation (also synced with Overleaf)
- `stata.toc` and `wyoung.pkg` - Stata package distribution metadata (files installed from `src/`)

## Architecture

The `.ado` file contains four programs:

1. **`wyoung`** (main) - Supports two syntax variants:
   - **Syntax 1**: Multiple outcomes with one model template using `OUTCOMEVAR` placeholder (e.g., `wyoung mpg turn, cmd(regress OUTCOMEVAR x) familyp(x)`)
   - **Syntax 2**: Multiple distinct models passed as separate strings in `cmd()`

2. **`_wyoung_shuffle`** - Default permutation program for stratified cluster-level shuffling

3. **`_wyoung_fvexpandnobase`** - Helper for factor variable expansion

4. **`_wyoung_assert_constant`** - Helper that checks a permutation variable is constant within clusters

### Algorithm Flow

The main program follows these steps:
1. Parse syntax and validate options (extensive error checking)
2. Estimate K initial models, extract unadjusted p-values (tries `lincom`, falls back to `nlcom` for nonlinear hypotheses)
3. Bootstrap/permutation loop (N replications): resample data, re-estimate each distinct model once, compute resampled p-values. Replications where any p-value is missing are dropped. Enforce monotonicity via successive minima
4. Compute Westfall-Young adjusted p-values with monotonicity enforcement via successive maxima
5. Compute Bonferroni-Holm and Sidak-Holm adjusted p-values

### Key Coding Patterns

- Requires Stata version 16+ (`version 16`); `set fvbase`, used to expand `familyp()`, is documented from Stata 16 on
- Uses Mata for string operations (e.g., `mata: st_local("cmd", strtrim(...))`)
- Heavy use of `tempvar`, `tempname`, `tempfile` for scratch data
- `preserve`/`restore` blocks for safe data manipulation during resampling
- Hypothesis count K = num_subgroups x num_familyp x num_outcomes x num_controls
- The `OUTCOMEVAR` and `CONTROLVARS` placeholders in `cmd()` are substituted at runtime

## Package Distribution

- **GitHub install**: `net install wyoung, from("https://raw.githubusercontent.com/reifjulian/wyoung/master") replace`
- **SSC install**: `ssc install wyoung, replace`
- The `wyoung.pkg` file specifies which files from `src/` are installed

### Releasing a new version

Update all of the following together:

- The version number and date on the first line of `src/wyoung.ado`, plus a changelog line below it
- "Current version" and "Update History" in `README.md`
- "Current version" in this file
- The `d Distribution-Date:` line in `wyoung.pkg` (format `yyyymmdd`). `ado update` compares this date with the one stored when the user installed the package, so if it is not advanced, users who installed from GitHub are told their copy is up to date and do not receive the new version
