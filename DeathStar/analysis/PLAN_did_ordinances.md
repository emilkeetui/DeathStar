# Plan: ZCTA difference-in-differences and event studies for the Dallas ordinance and the HB 2127 repeal

Status: draft for review, updated 2026-12-08. Nothing is built yet.

## 1. Goal

Estimate the effect of municipal heat ordinances on workers' comp medical
billing with two designs, each estimated as a monthly event study and as a
regular two-way fixed-effects difference-in-differences (DiD):

| Design | Event | Treated | Event date |
|---|---|---|---|
| A. Dallas ordinance | Ordinance takes effect | Dallas ZCTAs | 2016-01-01 |
| B. HB 2127 repeal | Ordinances pre-empted | Dallas and Austin ZCTAs | 2023-09-01 |

Each design has one treatment date, so the two-way fixed-effects estimator has
no staggered-timing bias and no heterogeneity-robust estimator is needed.

This differs from the existing event study (`event_study_ordinances.R`,
`es_zcta_panel.parquet`): there, suburbs are dropped in the main sample, the
repeal window starts 2020-09-01, the event time is in years or quarters, and
there is no DiD. That study is left unchanged.

## 2. Data

- **Input (read only):** `clean_dir/tx_zcta_daily_panel.parquet`, ZCTA x day,
  2010-01-01 to 2026-03-17, 1,999 ZCTAs in total. There are 1,934 ZCTAs before
  2020 and 1,989 from 2020 on (Census ZCTA redraw), so the panel is unbalanced.
  ZCTA fixed effects absorb this.
- **Outcomes:** institutional (SV2) bill counts only.
  - `visits_inst_home`, keyed by the worker's home ZIP: primary.
  - `visits_inst_fac`, keyed by the facility ZIP: secondary. 54% of facility
    postal codes are missing, and many are billing addresses.
  - Professional bills (`visits_prof_*`) are excluded because they are missing
    for all of 2020.
  - Institutional coverage runs 2010-01-01 to 2026-02-20. Days outside it are
    NA and dropped.
- **Ordinance dates:** read with `load_ordinance_dates()` (`es_config.R`) from
  `raw_dir/ordinances/Anti-deathstar_ordinances.xlsx`, never hard-coded.
  `hb2127_date` comes from `rd_config.R`.

## 3. Treatment and control groups

A ZCTA is "in" a city on a date if `in_<city>` is TRUE that day, meaning the
ZCTA overlaps the city's boundary for that year. Groups are fixed at reference
dates, so annexation does not move ZCTAs between groups during a window.

**ZIP 75054 is dropped from both designs.** It joined the panel in 2020, when
the ZCTAs were redrawn, already inside Dallas, so it was not treated from the
Dallas event date.

### Design A: Dallas ordinance

- **Window:** 2010-01-01 to 2023-08-31 (the day before HB 2127).
- **Treated:** in Dallas on 2016-01-01. 88 ZCTAs.
- **Excluded:** in Austin on 2023-08-31 (54), in San Antonio on 2023-08-31
  (69), and 75054.
- **Control:** every other ZCTA. 1,787 ZCTAs.

### Design B: HB 2127 repeal

- **Window:** 2016-01-01 (both ordinances in force) to 2026-02-20 (end of
  institutional data).
- **Treated:** in Dallas or Austin on 2023-08-31, without 75054. 142 ZCTAs:
  88 Dallas and 54 Austin.
- **Excluded:** in San Antonio on 2023-08-31 (69), and 75054.
- **Control:** every other ZCTA. 1,787 ZCTAs.

Designs A and B end up with the same 1,787 controls.

### Falsification check: San Antonio in design B

- **Model:** the same as design B, with San Antonio's 69 city ZCTAs (in San
  Antonio on 2023-08-31) as the "treated" group in place of Dallas and Austin.
  Dallas and Austin city ZCTAs and 75054 are excluded.
- **Controls:** the same 1,787 controls (1,506 without suburbs).
- **What is run:** the same window, versions, models, outcomes, samples and
  randomization inference as design B.
- **Logic:** San Antonio's ordinance was in force for one day, so the repeal
  removed almost nothing there. A San Antonio estimate close to the
  Dallas/Austin estimate means the repeal estimate reflects a shared post-2023
  change in billing, not the repeal.
- **Reporting:** in the design B tables (section 6), not only in the log.

### Robustness: no suburbs

Also drop the non-city ZCTAs in the three city CZs: Dallas 423, Austin 482 and
San Antonio 480. That is 281 ZCTAs, leaving **1,506 controls** in both designs;
the treated groups are unchanged.

Reason: outcomes are keyed by home ZIP, so a suburban resident who works in
Dallas or Austin is covered by the ordinance but counted as a control. That
biases the main estimate toward zero.

### Boundary details checked (2026-12-08)

- **ZIP 75040** was inside Dallas in 2010-2012 only. It is not in Dallas on
  either reference date, so it is a control in the main sample. It lies in CZ
  423, so the no-suburbs sample drops it.
- **Austin and San Antonio:** every ZCTA ever inside either city is inside it
  on 2023-08-31. Using 2023-08-31 as the reference date loses nothing.
- **ZCTAs in more than one CZ:** 12 ZCTAs carry more than one `cz_id` across
  boundary vintages. Each ZCTA gets one fixed `cz_id` per design, used for
  clustering and randomization inference. It is the ZCTA's `cz_id` on the
  event date. ZCTAs not yet in the panel on that date (2020-vintage ZCTAs in
  design A) use their first observed `cz_id`. The no-suburbs rule drops
  a ZCTA if any of its `cz_id` values is 423, 480 or 482. 4 of the 281
  suburb ZCTAs also carry a CZ 475, 500 or 505 assignment, and they are
  dropped as well.

## 4. Specifications

All models are Poisson (`fixest::fepois`), because the outcomes are daily
counts with many zeros. They are fitted on daily observations, with standard
errors clustered by CZ. ZCTA fixed effects are nested within CZ fixed
effects, so they satisfy the project rule that models include CZ fixed
effects.

Each design is estimated in two versions:

| Version | Treatment terms | Fixed effects |
|---|---|---|
| **Level** (no heat) | treatment x event time, or `treat_post` | `zcta5 + date` |
| **Heat** (project Equation 1) | the level terms, plus the same terms interacted with temperature bins | `zcta5^tbin + date^tbin` |

### 4.1 Treatment variables

- **Dallas (A):** `treat_post = treated x (date >= 2016-01-01)`. This is
  `city_ord` in the project's naming.
- **Repeal (B):** `treat_post = treated x post_repeal`, where
  `post_repeal = (date >= 2023-09-01)`. A positive coefficient means bills
  rose once the ordinance stopped applying.
- `treated` and `post` on their own are absorbed by the fixed effects.

### 4.2 Event time

Event time is counted in whole calendar months since the event date. Both
event dates fall on the 1st of a month, so month 0 is the event month.

- **Monthly (main):** `event_time_m`. Months -36 and earlier are pooled, as
  are months +36 and later. Month -1 is the reference.
- **Quarterly (robustness):** `event_time_q`. Quarters -12 and earlier are
  pooled, as are quarters +12 and later (both 36 months). Quarter -1 is the
  reference.

| Design | Monthly coefficients | Quarterly coefficients |
|---|---|---|
| A (2010-01 to 2023-08) | <=-36, -35 ... -2, 0 ... 35, >=+36 | <=-12, -11 ... -2, 0 ... 11, >=+12 |
| B (2016-01 to 2026-02) | <=-36, -35 ... -2, 0 ... 29 | <=-12, -11 ... -2, 0 ... 9 |

Design B's post-period is 30 months, so its upper pool is never reached.
February 2026 is a partial month (data end 2026-02-20).

### 4.3 Level version

```r
# Event study
fepois(y ~ i(event_time, treated, ref = -1) | zcta5 + date, cluster = ~cz_id)
# DiD
fepois(y ~ treat_post | zcta5 + date, cluster = ~cz_id)
```

### 4.4 Heat version (project Equation 1)

**Temperature bins** use daily maximum temperature (`tmax_f`), following the
project naming:
- `tbin_low_80` (the reference bin)
- `tbin_80_90`
- `tbin_90_95`
- `tbin_95_100`
- `tbin_100_high`

These are the same breaks as the existing study (`tbin_breaks` in
`es_config.R`).

```r
# DiD
fepois(y ~ treat_post + i(tbin, treat_post, ref = "tbin_low_80")
       | zcta5^tbin + date^tbin, cluster = ~cz_id)
# Event study
fepois(y ~ i(event_time, treated, ref = -1)
         + i(event_time, treated_tbin_80_90,   ref = -1)
         + i(event_time, treated_tbin_90_95,   ref = -1)
         + i(event_time, treated_tbin_95_100,  ref = -1)
         + i(event_time, treated_tbin_100_high, ref = -1)
       | zcta5^tbin + date^tbin, cluster = ~cz_id)
```

- **Coefficients.** `treat_post` is the effect on days below 80 F. The
  coefficient π_k on `treat_post x tbin_k` is the additional effect on days
  in bin k. The coefficients of interest are π for `tbin_95_100` and
  `tbin_100_high`: the ordinance should lower bills on hot days, and the
  repeal should raise them.
- **Why the bin-specific fixed effects.** `zcta5^tbin` and `date^tbin` absorb
  each ZCTA's own response to temperature and any statewide change in the
  heat response over time. Without them, π_k would also pick up the pre-period
  gap in heat response between treated and control ZCTAs (`treated x tbin`)
  and statewide changes after the event (`post x tbin`). This is the
  difference-in-differences version of Equation 1, as in the existing
  `fit_tbins()`.
- **Thin cells.** In winter months, treated ZCTAs have no days at or above
  95 F. Monthly event-time coefficients for the hot bins are therefore
  unidentified in those months and dropped. This is expected, not an error.
  The plots show the hot-bin coefficients only where they are identified, and
  the log reports how many treated ZCTA-days fall in each bin and period.

### 4.5 Event-study summaries

- **Post-period average.** For each coefficient series (level, or π_k for a
  bin), report a weighted average of the post-period coefficients. The
  weights are the number of treated ZCTA-days in each period, counting only
  days in that bin for π_k.
  - The pooled +36 period therefore counts in proportion to its length,
    rather than as one period.
  - For the hot bins, months with no hot days get no weight, which avoids the
    erratic winter coefficients the existing study found.
  - This replaces the equal-weight `es_post_avg()`. Its standard error comes
    from the full covariance matrix.
- **Pre-trend test.** A joint Wald test on the pre-period coefficients,
  excluding the pooled -36 period. It uses ZCTA-clustered covariance, because
  the CZ-clustered matrix is singular with one or two treated CZs.

## 5. Inference

CZ-clustered standard errors are reported as required, but there is one
treated CZ in A and two in B, so they are unreliable. The p-values to rely on
come from **randomization inference**, done the same way as `run_ri()` in the
existing study:

1. **Placebo pool:** the 46 control CZs, meaning all CZs except 423, 480 and
   482.
2. **Placebo treatment:** each placebo CZ's ZCTAs are treated in turn. The
   real treated ZCTAs and the excluded ZCTAs are left out of the placebo fits.
   In the main design, suburbs in CZs 423, 480 and 482 stay in as controls.
3. **Statistics:**

   | Version | DiD statistic | Event-study statistic |
   |---|---|---|
   | Level | `treat_post` coefficient | Weighted post-period average and pre-trend statistic |
   | Heat | π for `tbin_95_100` and π for `tbin_100_high`, each tested separately | Weighted post-period average of each, and pre-trend statistic |

   Two-sided p = (1 + #|placebo| >= |actual|) / (1 + n). The smallest
   attainable value is 1/47 = 0.021.
4. **Grain and fixed effects.** Refits use cells with a `log(n_days)` offset,
   as in the existing code.

   | Version | Cell | Fixed effects |
   |---|---|---|
   | Level | ZCTA x calendar month | `zcta5 + month` |
   | Heat | ZCTA x calendar month x bin | `zcta5^tbin + month^tbin` |

   - A cell containing any NA day drops out.
   - The actual estimate is refitted at the same grain, so actual and placebo
     estimates are comparable.
   - Both event dates fall on the 1st of a month, so event time and
     `treat_post` are constant within a month cell.
   - All event-study and DiD models get randomization inference, including
     the quarterly event studies and the San Antonio check.
5. **Plots:** each event-study plot shows the placebo 5th-95th percentile
   band in grey.

## 6. Outputs

The full set is:
- 3 treatment groups (Dallas for design A; Dallas/Austin and San Antonio for
  design B)
- x 2 versions (`level`, `heat`)
- x 2 outcomes (`inst_home`, `inst_fac`)
- x 2 samples (`main`, `nosub`)
- x 3 models (monthly event study, quarterly event study, DiD)
- = 72 daily fits, each with 46 placebo refits.

The file-name token `{design}` takes three values: `dallas`, `repeal` and
`repeal_sa`.

| Output | Contents |
|---|---|
| `output/figures/did_es_{design}_{version}_{outcome}_{month,quarter}[_nosub].png` | Event-study plots with the randomization-inference band. The heat version has one panel per bin |
| `output/tables/did_es_{design}_{version}_{outcome}_{month,quarter}[_nosub]_coefs.csv` | Event-time coefficients, with a bin column for the heat version |
| `output/tables/did_dallas_{version}.tex` | Columns: outcome x sample (4) |
| `output/tables/did_repeal_{version}.tex` | Columns: outcome x sample x group: Dallas/Austin, then San Antonio (8) |
| `intermediate_dir/logs/did_ordinances.log` | Group counts, sample sizes, treated ZCTA-days per bin and period, timings, package versions |

**Table rows:**
- DiD coefficient(s): estimate, CZ-clustered SE, `exp(b) - 1` as a percent
  change, randomization-inference p.
- Event-study weighted post-period average from the monthly and quarterly
  models, with randomization-inference p.
- Pre-trend p values: Wald, and randomization inference.
- Observations.
- Treated and control ZCTAs and CZs.

The heat tables report the `tbin_95_100` and `tbin_100_high` rows. The other
bins go in the coefficient CSVs.

Table notes must state:
- the expected signs (section 7.2);
- that CZ-clustered SEs rest on one or two treated clusters, and the
  randomization-inference p is the one to rely on;
- that the San Antonio column is a falsification check, expected to be about
  zero.

## 7. Implementation details

### 7.1 Files

1. **`DeathStar/build/build_did_panel.R`** writes the new file
   `intermediate_dir/did_zcta_panel.parquet`. The existing
   `es_zcta_panel.parquet` is not touched.
   - **Columns:** `zcta5`, `date`, `cz_id_dallas`, `cz_id_repeal` (fixed CZ
     per design, section 3), `visits_inst_home`, `visits_inst_fac`,
     `inst_covered`, `tmax_f`, `tbin`.
   - **Group codes:** `grp_did_dallas`, `grp_did_repeal`, `grp_did_repeal_sa`,
     and a `_nosub` version of each. 1 = treated, 0 = control, NA = excluded.
   - **Count check:** stop with an error unless the distinct-ZCTA counts over
     the whole panel, before any date window is applied, are exactly:

     | Group column | Treated | Control |
     |---|---|---|
     | `grp_did_dallas` | 88 | 1,787 |
     | `grp_did_repeal` | 142 | 1,787 |
     | `grp_did_repeal_sa` | 69 | 1,787 |
     | each `_nosub` version | unchanged | 1,506 |

     Also stop if 75054 has any non-NA code, or if any city ZCTA (Dallas,
     Austin or San Antonio) is coded 0 in any group column. Fewer ZCTAs will have data
     inside each window; log those counts, but do not check them.
   - **Skip rule:** the script skips the build if the output exists, as
     `build_es_panel.R` does.
   - **Sources:** `tmax_f = tmax * 9/5 + 32`. `tbin` is a factor with levels
     `tbin_low_80`, `tbin_80_90`, `tbin_90_95`, `tbin_95_100`,
     `tbin_100_high`, from `tbin_breaks` in `es_config.R` with `right = FALSE`.
2. **`DeathStar/analysis/es_config.R`** changes:
   - Add `"month"` to `event_time()`, returning whole months (the existing
     `m` before flooring).
   - Before and after the edit, call `event_time()` with the existing year
     and quarter arguments on every date from 2010-01-01 to 2026-03-17.
     Results must be identical: the existing study must not change.
3. **`DeathStar/analysis/did_ordinances.R`** runs the estimation, inference,
   figures and tables.
   - **Reuse:** `es_coefs()`, `es_pretrend_p()` and `es_pretrend_stat()` are
     already in `es_config.R`. `es_plot()`, `collapse_month()` and the
     `run_ri()` pattern are in `event_study_ordinances.R`. If one of those is
     needed in both scripts, move it into `es_config.R` rather than copying
     it, and confirm that `event_study_ordinances.R` still finds it.
   - **Pre-period exclusion:** the existing pre-trend helpers select event
     times < 0. Pass the pooled -36 (or -12) period to exclude.
   - **Heat event study:** build `treated_<bin> = treated * (tbin == <bin>)`
     for the four non-reference bins, then use one
     `i(event_time, treated_<bin>, ref = -1)` term per bin.
   - **Heat DiD:** use `i(tbin, treat_post, ref = "tbin_low_80")`.
   - **Weighted post-period average:** weights are treated ZCTA-days with a
     non-NA outcome in each post period, counted within the bin for π_k.
     Coefficients that fixest drops (unidentified) get weight 0. SE is
     `sqrt(w' V w)`, with the weights summing to 1.
   - **Inference:** cluster by `cz_id_dallas` or `cz_id_repeal`.
4. **Run and document:**
   - Add a step to `analysis/run_san_antonio_rd.R` and `run_all.sh`.
   - Add a section to `analysis/README.md`.
   - Add a line for the new intermediate file to `DATA.md`.

### 7.2 Expected signs (fixed before running)

| Design | Level | Hot bins (95-100, 100+) |
|---|---|---|
| Dallas adoption | Negative | Negative |
| Repeal, Dallas/Austin | Positive | Positive |
| Repeal, San Antonio | About 0 | About 0 |

### 7.3 Environment

- R 4.6.1. `Rscript` is not on PATH; use
  `"/c/Program Files/R/R-4.6.1/bin/Rscript.exe"` (Git Bash).
- Run from the repo root (`Z:/ek559/DeathStar`), because the scripts source
  `DeathStar/utils/project_paths.R` with relative paths.
- Packages: `fixest`, `arrow`, `dplyr`, `ggplot2`, `readxl`. These are already
  used by the existing study.

## 8. Cost and run time: stop points

Run in this order. Stop and report to the user at each **STOP**.

1. Build the panel (about 2-3 minutes, about 200 MB; `build_es_panel.R` took
   2.3 minutes for a similar file). Check that the log's group counts match
   section 7.1.
2. **Benchmark** on a 1% ZCTA sample, with treated ZCTAs always kept: one
   daily fit of each model x version, and one month-grain refit of each.
   Extrapolate to 72 daily fits and 72 x 46 refits.
3. **STOP:** report the estimated total time. If it is more than 10 minutes,
   wait for approval (CLAUDE.md).
4. Run the full set. Before calling the run finished, check that:
   - every output file in section 6 exists;
   - no table cell is NA except the documented unidentified hot-bin months;
   - the monthly and quarterly level post-period averages have the same sign
     and are within a factor of about 2 of each other.
   If any check fails, **STOP** and report it; do not tune the design to fix
   it.
5. Report the results against the expected signs in section 7.2, including
   when they disagree. Do not change the specification after seeing the
   results.

## 9. Branch and git

- The current branch is `r-port-rd-analysis`. Create `did-ordinances` from it,
  since the code reuses this branch's event study.
- Untracked files on the branch (`output/tables/rd_diff_in_disc_summary_*.xlsx`,
  `lit/`, `box_folder_structure/`, `.claude/`, `PLAN_rd_r_port.md`) are not
  part of this work. Do not commit them.
- Commit this plan and the new scripts and outputs only. Changes reach `main`
  through a pull request.

## 10. Decisions (2026-12-08)

1. ZIP 75054 is dropped from both designs.
2. Windows: A is 2010-01-01 to 2023-08-31; B is 2016-01-01 to 2026-02-20.
3. Main sample: controls are all ZCTAs outside the three cities. Robustness:
   no suburbs.
4. Each design gets an event study and a regular DiD.
5. Institutional bills only. Professional bills are excluded because of the
   2020 gap.
6. Monthly event time, pooled at -36 and +36 months. Quarterly event time is
   the robustness check.
7. Two versions per design: level (no heat) and heat (temperature-bin
   interactions, as in Equation 1).
8. No other robustness checks for now: no `log1p` OLS and no placebo date.
9. The San Antonio falsification check in design B is kept and reported in
   the tables.

## 11. Run 1 scope: level fits and DiD only (decided 2026-12-08)

The heat event study (section 4.4, event-study part) is **deferred**. Every
other part of the plan is unchanged: windows, groups, samples, outcomes,
monthly and quarterly event time with ends pooled at 36 months (12 quarters),
and randomization inference.

### 11.1 Why the heat event study is deferred

- **No support in the reference period for some bins.** Summer months have
  no days below 80 F, and winter months have no days at 90 F or above, so the
  reference period has no treated observations in some bins:
  - Dallas, month -1 (December 2015): 90-95, 95-100 and 100+ bins.
  - Repeal, month -1 (August 2023): below-80 bin.
  - Quarterly event time has the same problem in some bins.
- **Consequence.** That bin's coefficients are only identified up to an
  arbitrary constant, and the interaction coefficients inherit it. The 3%
  smoke test gave offsetting estimates of about +9 and -10 in the repeal
  quarterly heat fit.
- **Run time.** The heat event-study refits were about 22 of the 30
  benchmark hours.
- **Options for later:**
  - per-bin series with annual event time;
  - per-bin series, monthly, normalised to each bin's pre-period average;
  - heat DiD only.

  Annual event time has thin post-period support for the repeal: two summers.

### 11.2 Fits in run 1

| Version | Monthly event study | Quarterly event study | DiD |
|---|---|---|---|
| Level | yes | yes | yes |
| Heat | no | no | yes |

- **Fits:** 3 treatment groups x 2 outcomes x 2 samples = 12 combinations,
  each with 4 fits. That is 48 daily fits, each with 46 placebo refits at the
  month grain.
- **The heat DiD needs no event time.** Its coefficients (`treat_post` and
  `treat_post x tbin_k`) are identified wherever both treated and control
  ZCTAs have days in a bin before and after the event. That holds for every
  bin in both designs.

### 11.3 Code changes

1. **`did_ordinances.R`:**
   - Add a switch `did_heat_es` (default `FALSE`). When it is `FALSE`, heat
     fits run only for `did`, and the heat cells are collapsed only for the
     heat DiD's randomization inference.
   - Where to add the switch: at the top of the
     `for (m in did_models_run)` loop, add
     `if (v == "heat" && m != "did" && !did_heat_es) next`.
   - Heat tables (`did_{dallas,repeal}_heat.tex`) report only the DiD rows:
     below 80 F, 95-100 F and 100+ F, each with the estimate (SE), percent
     change and randomization-inference p. In the `blocks` loop, add the
     event-study rows only when `v == "level" || did_heat_es`.
   - **Fix the N rows.** `nfun()` takes the Observations and Treated/Control
     rows from `did_models_run[1]` (`es_month`). Heat has no `es_month`
     result, so those rows would be blank. Use the `"did"` result instead; it
     exists for both versions and has the same sample.
   - **Heat caption.** Drop the sentence about event-study post averages and
     pooled ends. Add: "The heat event study is deferred: the reference month
     has no treated days in some temperature bins (PLAN_did_ordinances.md,
     section 11.1)."
   - Leave the heat event-study code in place, behind the switch.
2. **`analysis/README.md`:** say that run 1 has no heat event study, with a
   pointer to this section.

### 11.4 Expected outputs

| Output | Count |
|---|---|
| `did_es_{dallas,repeal,repeal_sa}_level_{inst_home,inst_fac}_{month,quarter}[_nosub].png` | 24 figures |
| Matching `_coefs.csv` files | 24 |
| `did_{dallas,repeal}_level.tex`, `did_{dallas,repeal}_heat.tex` | 4 tables |
| `intermediate_dir/logs/did_ordinances.log` | 1 log |

No `did_es_*_heat_*` files are written.

### 11.5 Cost (from the 1% benchmark, scaled linearly by rows)

| Design | Per combination | Combinations | Total |
|---|---|---|---|
| Dallas | about 19.5 min | 4 | about 78 min |
| Repeal and San Antonio | about 12 min | 8 | about 96 min |
| **All** | | | **about 3 hours** |

- Most of the time goes to the daily level event-study fits (Dallas about
  3 min each) and their 46 refits each.
- Peak memory in the benchmark was 7.7 GB. The full panel needs more, so
  check that free RAM is above about 16 GB before starting.
- This exceeds the 10-minute rule, so the user approves before step 3 of
  section 11.6.

### 11.6 Steps and stop points

1. **Make the section 11.3 changes and smoke test** at 3% of controls, all
   three treatment groups, both samples, one outcome, writing to the
   scratchpad (`did_output_dir`, `did_log_name`). Check:
   - no `did_es_*_heat_*` files are written, and the log shows no heat
     `es_month` or `es_quarter` fits;
   - the heat tables have only DiD rows, and their Observations and
     Treated/Control rows are filled in;
   - the level figures' two-line subtitles are not cut off (open one PNG);
   - the level tables have no empty cells.
2. **Commit** on `did-ordinances`.
3. **STOP: user approval** for the full run (about 3 hours). Then:
   - **Memory check:** in PowerShell, run
     `(Get-CimInstance Win32_OperatingSystem).FreePhysicalMemory / 1MB`
     (GB free). If it is below 16, **STOP** and report.
   - **Existing outputs:** if any `output/figures/did_es_*` or
     `output/tables/did_*` file exists, **STOP** and ask (CLAUDE.md). The
     script skips existing files unless `did_overwrite` is set.
   - **Run:** from the repo root, with the Bash tool's
     `run_in_background: true`:

     ```bash
     "/c/Program Files/R/R-4.6.1/bin/Rscript.exe" DeathStar/analysis/did_ordinances.R > "<scratchpad>/did_full.out" 2>&1
     ```

     Wait for the completion notification; do not poll. Progress is in
     `intermediate_dir/logs/did_ordinances.log`. If the run fails, read the
     end of `did_full.out` and the log, fix only a clear code error, re-run
     only what failed (use the `did_designs_run` / `did_samples_run`
     switches), and report what was fixed.
4. **Checks** (replacing section 8 step 4 for this run):
   - all 24 figures, 24 coefficient CSVs and 4 tables exist;
   - no empty table cells. "--" (unidentified estimate) and "NA" p values
     are allowed only if the log explains them; list each one in the report;
   - each design's log shows 46 placebo refits (smaller counts mean refits
     failed);
   - monthly and quarterly level post averages agree: the difference is
     less than twice the larger of their SEs. Do **not** require the same
     sign; near-zero estimates can differ in sign by chance.

   If any check fails, **STOP** and report.
5. **Report** the results against the expected signs (section 7.2), with
   the San Antonio column read as the falsification check. Do not change the
   specification after seeing the results.
6. **Commit** the outputs. Open a pull request to `main` only when the user
   asks.

## 12. Run 2: trimmed to ±36 months (decided 2026-12-08; not yet run)

Only the trimmed run is done. The untrimmed full plan (sections 4-8, 72 fits)
is **not** run. Run 1 outputs (section 11) stay in place for comparison.
**Do not start any run until the user approves it** (section 12.6).

### 12.1 Trim

Keep only days within 36 months of the event date: from
`event_date - 36 months` (inclusive) to `event_date + 36 months` (exclusive),
intersected with the design window.

| Design | Event date | Trimmed window | Event months | Quarters | Share of untrimmed rows |
|---|---|---|---|---|---|
| A Dallas | 2016-01-01 | 2013-01-01 to 2018-12-31 | -36 ... 35 | -12 ... 11 | about 44% |
| B repeal, San Antonio | 2023-09-01 | 2020-09-01 to 2026-02-20 | -36 ... 29 | -12 ... 9 | about 54% |

- Nothing is pooled any more: month -36 and quarter -12 are ordinary single
  periods. The pre-trend Wald test and RI pre-trend statistic therefore use
  **all** pre-period coefficients except the reference (`min_k = -Inf`).
- Treated and control groups, samples, outcomes, fixed effects, clustering,
  randomization inference (46 placebo CZs, month cells) and expected signs
  (section 7.2) are unchanged.
- The DiD estimates change too, because the DiD uses the trimmed window.

### 12.2 Fits

| Version | Monthly ES | Quarterly ES | Annual ES | DiD |
|---|---|---|---|---|
| Level | yes | yes | no | yes |
| Heat | no | no | **yes (12.3)** | yes |

12 combinations (3 groups x 2 outcomes x 2 samples) x 5 fits = 60 daily fits,
each with 1 actual and 46 placebo cell refits.

### 12.3 Heat event study: annual event time per bin (decided 2026-12-08)

**Why annual (the quarterly and monthly versions are not identified).**

The trim does not fix the identification problem of section 11.1. Treated
ZCTA-days in the reference quarter (-1), counted from `did_zcta_panel.parquet`
on 2026-12-08:

| Group | Reference quarter | Below 80 | 80-90 | 90-95 | 95-100 | 100+ |
|---|---|---|---|---|---|---|
| Dallas | Oct-Dec 2015 | 6,476 | 1,151 | 352 | 117 | **0** |
| Dallas + Austin | Jun-Aug 2023 | **65** | 1,375 | 1,964 | 3,496 | 6,164 |
| San Antonio | Jun-Aug 2023 | **4** | 666 | 605 | 1,469 | 3,604 |

So quarterly event time leaves the Dallas 100+ bin unidentified and pins
every repeal bin to 65 (or 4) treated ZCTA-days below 80 F. Monthly is worse
(section 11.1). Every event **year** has treated days in all five bins,
including the reference year -1.

**Event time.** `event_time_y` = whole years since the event date,
`floor(event months / 12)`, reference year -1. With the trim nothing is
pooled.

| Design | Year -1 (reference) | Years | Notes |
|---|---|---|---|
| A Dallas | calendar 2015 | -3 ... 2 (2013-2018) | full years |
| B repeal, San Antonio | Sep 2022-Aug 2023 | -3 ... 2 | year 2 is Sep 2025-Feb 2026: no summer; its hot-bin coefficients rest on Sep-Oct 2025 only |

Both event dates fall on the 1st of a month, so event years are constant
within calendar months (the randomization-inference cell grain).

**Specification: base plus increments (form 2, decided 2026-12-08).** This
is the existing heat event-study formula (`es_rhs_heat`, section 4.4) with
annual event time; the code's existing `event_time` column is set to
`event_time_y`:

log E[y_zt] = Σ_{k≠-1} θ_k D_z Y_k(t) + Σ_{b=1..4} Σ_{k≠-1} π_{b,k} D_z B_b(z,t) Y_k(t) + α_{z,b} + δ_{t,b}

```r
fepois(y ~ i(event_time, treated, ref = -1)
         + i(event_time, treated_tbin_80_90,    ref = -1)
         + i(event_time, treated_tbin_90_95,    ref = -1)
         + i(event_time, treated_tbin_95_100,   ref = -1)
         + i(event_time, treated_tbin_100_high, ref = -1)
       | zcta5^tbin + tfe^tbin, cluster = ~cz)
```

- **θ_k** (series key `tbin_low_80`, variable `treated`) = change in
  treated-minus-control log visits on days below 80 F in year k, relative
  to year -1.
- **π_{b,k}** (series keys `tbin_80_90` ... `tbin_100_high`) = the extra
  effect on bin-b days relative to days below 80 F (the Equation 1
  coefficient). The coefficients of interest are π for 95-100 and 100+.
- Every bin is normalised to its own year -1. A bin's own effect is
  θ_k + π_{b,k}; it is not computed or plotted in this run.
- Same model as the existing study's `fit_tbins()`
  (`event_study_ordinances.R`, about line 103), on the DiD groups, samples
  and trimmed windows; and the same parametrisation as the heat DiD
  (`treat_post + i(tbin, treat_post)`).

**Summaries and inference.** All of these already exist in the code and
need no new functions:
- **Post average** per series via `wpost_avg()` with `weights_by_k(d, bin)`:
  θ weighted by treated below-80 days per year, π_b by treated bin-b days
  per year. SE from the covariance matrix.
- **Pre-trend:** Wald test (ZCTA-clustered, `es_pretrend_p`) on years -3
  and -2 for each series, and the RI pre-trend statistic
  (`es_pretrend_stat`). Two pre-years make this a weak test; say so in the
  table note.
- **Randomization inference** (`run_ri()`): statistics `post_<key>` and
  `pre_<key>` for every series; the table reports them for `tbin_low_80`,
  `tbin_95_100` and `tbin_100_high`. Cells are ZCTA x calendar month x bin
  with `zcta5^tbin + tfe^tbin` (tfe = month index) and the `log(n_days)`
  offset, as for the heat DiD.
- **Expected signs (section 7.2):** Dallas π negative; repeal Dallas/Austin
  π positive; San Antonio about 0.

**Known limits:** coarse timing, each hot-bin coefficient rests on one
summer, a single-summer reference year, a weak pre-trend test, and a
different time unit from the level figures.

### 12.4 Code changes (`did_ordinances.R`)

1. **Switch** `did_trim_months` (default `NULL` = no trim, so run 1 still
   reproduces). For run 2 set `did_trim_months <- 36`.
2. **`prep_did()`:** when the switch is set, replace the window with
   `start = max(des$start_date, seq(des$event_date, by = "-36 months", length.out = 2)[2])`
   and `end = min(des$end_date, seq(des$event_date, by = "36 months", length.out = 2)[2] - 1)`.
   Log the trimmed window and row counts per design and sample.
3. **Pre-trend tests:** `extract_stats()` (about line 222 and 226) passes
   `min_k = win[1]`. Change both calls to
   `min_k = if (is.null(did_trim_months)) win[1] else -Inf`, so with the trim
   no pre-period is excluded.
   Also add a trimmed-window helper `did_window(des)` returning the
   (start, end) dates of item 2; use it in `prep_did()`, the DESIGN log
   header (about line 389) and the table captions (item 6).
4. **Output names:** append `_trim36` to every figure, coefficient CSV and
   table name (before `.png` / `_coefs.csv` / `.tex`), and use log name
   `did_ordinances_trim36`. Run 1 files are never overwritten.
5. **Plots (`did_plot()`):** with the trim, drop the "≤" / "≥" end labels and
   the "; ends pooled" x-axis text; x range is the trimmed event times.
6. **Table captions:** take the window from the trimmed dates instead of the
   hardcoded text (lines ~517-521), and replace "event-time ends are pooled at
   36 months (12 quarters)" with "sample trimmed to 36 months either side of
   the event".
7. **Annual heat event study (section 12.3, form 2).** `fit_did_model()`,
   `es_series()`, `wpost_avg()` and `weights_by_k()` need **no** change:
   for model `"es_year"` and version `"heat"` they already fit `es_rhs_heat`
   and return the series `tbin_low_80` (θ) and `tbin_80_90` ...
   `tbin_100_high` (π). Every place that maps a model to its event-time
   unit must learn `"year"`:

   | Where (approx. line) | Change |
   |---|---|
   | `did_windows` (63) | add `year = c(-3, 3)` |
   | `did_models` (62) | add `"es_year"` |
   | `prep_did()` (125-126) | add `d$event_time_y <- event_time(ud, des$event_date, "year", did_windows$year)[ix]` |
   | `collapse_cells()` keys (141) | add `"event_time_y"` |
   | `run_ri()` (237) | `unit <- switch(model, es_quarter = "q", es_year = "y", "m")` |
   | model loop, event time (415) | `dv$event_time <- dv[[switch(m, es_quarter = "event_time_q", es_year = "event_time_y", "event_time_m")]]` |
   | model loop, `unit_full` (417) | `switch(m, es_quarter = "quarter", es_year = "year", "month")` |
   | model loop, gating (412) | replace with: `if (v == "heat" && m %in% c("es_month", "es_quarter") && !did_heat_es) next` and `if (v == "level" && m == "es_year") next` |
   | reference-period log (397-398) | also print treated ZCTA-days by bin in event year -1 |
   | `did_plot()` (279) | `step <- switch(unit_full, month = 12, quarter = 4, year = 1)` |

   - **Panel labels.** For the annual heat figure, label the series
     "Below 80 F" and "80-90 F minus below 80 F", ..., "100 F and above
     minus below 80 F" (the π meaning). Do not change `bin_labels_pretty`,
     which the DiD table rows use.
   - **Figure:** five panels in bin order, x axis "Years since ...", grey
     placebo band. For the repeal and San Antonio, add to the subtitle:
     "Year 2 is Sep 2025-Feb 2026 (no summer)."
   - **Heat tables:** inside the `blocks` loop (about line 502), when
     `v == "heat"`, add after the three DiD rows:
     - "Event study, annual: post average" = `mk("es_year", paste0("post_", bk$key), "est")`
     - "  randomization-inference p" = `mk("es_year", paste0("post_", bk$key), "ri")`
     - "  pre-trend Wald p (ZCTA-clustered)" = `mk("es_year", paste0("pre_", bk$key), "wald")`
     - "  pre-trend randomization-inference p" = `mk("es_year", paste0("pre_", bk$key), "ri")`

     The blocks are `tbin_low_80`, `tbin_95_100`, `tbin_100_high`, so the
     hot-bin rows are π. Keep the monthly/quarterly heat rows behind
     `did_heat_es` as now.
   - **Heat caption:** replace the "heat event study is deferred" sentence
     with: "The heat event study uses annual event time (years -3 to 2,
     reference year -1) because the reference month or quarter has no
     treated days in some temperature bins; hot-bin rows are the extra
     effect relative to days below 80 F; with two pre-years the pre-trend
     tests are weak."
   - **Benchmark mode** (lines 322-366): compute `full_rows` with the
     trimmed window; time `es_year` (daily and cell) for heat instead of
     `es_month`; extrapolate as level `2 x es_month + did` (quarter assumed
     equal to month) and heat `es_year + did`, each with 46 cell refits;
     print "60 daily fits + 60 x 46 refits".
   - **Smoke-test check:** list any annual heat coefficient with
     |est| > 2 or NA; either is a sign of an identification problem.

### 12.5 Expected outputs

| Output | Count |
|---|---|
| `did_es_{dallas,repeal,repeal_sa}_level_{inst_home,inst_fac}_{month,quarter}[_nosub]_trim36.png` | 24 figures |
| `did_es_{dallas,repeal,repeal_sa}_heat_{inst_home,inst_fac}_year[_nosub]_trim36.png` | 12 figures |
| Matching `_trim36_coefs.csv` | 36 |
| `did_{dallas,repeal}_{level,heat}_trim36.tex` | 4 tables |
| `intermediate_dir/logs/did_ordinances_trim36.log` | 1 log |

### 12.6 Steps and stop points

1. Make the 12.4 changes. Smoke test at 3% of controls (all groups, both
   samples, one outcome) writing to the scratchpad; check the logged windows
   match 12.1, the plots have no pooled-end labels, the captions show the
   trimmed windows, the heat annual figures have five panels with
   coefficients in every bin and year (except where the log shows zero
   treated days), and no run 1 file changed (`git status output/`).
   If the annual heat coefficients look arbitrary (12.4 item 7), or the log
   shows zero treated days in any bin in event year -1, **STOP** and report.
   Run 1 should still reproduce with `did_trim_months` unset: check by
   re-running the 3% smoke test from section 11.6 into a second scratchpad
   folder and confirming the same level estimates as that smoke test.
2. Commit on `did-ordinances`.
3. **Benchmark** at 1% of controls on the trimmed panel, including one
   `es_year` heat fit and one of its cell refits per design, and report the
   estimate. Run 1 took 61 minutes, about a third of its 3-hour estimate;
   the level and DiD part of run 2 should take about 30 minutes. The annual
   heat event study is new, so report its benchmark separately.
4. **STOP: user approval** before the full run. Then follow section 11.6
   steps 3-6, with the `_trim36` file names and log, and these check
   changes: 36 figures, 36 coefficient CSVs and 4 tables; each of the 60
   fits shows 46 placebo refits.
