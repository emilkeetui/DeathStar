# Analysis scripts

Regression and estimation scripts. Start new scripts from `_template.R`,
`_template.py` or `_template.do`.

## San Antonio RD analysis (R port of the co-authors' Stata code)

Run everything with `Rscript DeathStar/analysis/run_san_antonio_rd.R` from the
repo root (needs `clean_dir/tx_cz_daily_panel.parquet`). From raw data:
`bash DeathStar/run_all.sh` (many hours; see the header of that file).

| Script | Replaces (Box `Analysis/Code`) | Outputs |
|---|---|---|
| `build/add_heat_index_cz.R` (+ `utils/heat_index.R`) | `0a.Add heat index to cz data.do` | `intermediate_dir/tx_cz_daily_panel_hi.{parquet,dta}` |
| `analysis/rd_san_antonio.R` | `rd.do` | `output/figures/rd_raw_{o}[_post].png`, `rd_plot_{o}[_post].png`, `rddensity_test[_post].png`; `output/tables/rd_summary_{o}.{csv,tex}` |
| `analysis/rd_diff_in_disc_san_antonio.R` | `rd_diff_in_disc.do` | `rddid_plot_{o}_{pre,post}.png`; `rd_diff_in_disc_table_{o}.tex`, `diff_in_disc_only_{o}.tex`, `rd_diff_in_disc_summary_{o}.{tex,xlsx}` |
| `figures/descriptives_san_antonio.R` | `descriptives_san_antonio_cz.do` | `sanant_*.png`, `sanant_{month,year}_summary.csv` |

`{o}` is one of the four outcomes in `analysis/rd_config.R` (the shared
constants, labels and plot theme). Logs go to `intermediate_dir/logs/`.
`0.Convert PIR data to Stata.do` (TxDOT workbooks) is not ported yet.

### Changes to the co-authors' code (need co-author confirmation)

1. **Blank file names**: `outcome` was a variable, so `rd_plot_`outcome'_pre.png`
   became `rd_plot__pre.png`. All names now include the outcome.
2. **Name collision**: diff-in-disc plots are `rddid_plot_*`, so they no longer
   share names with `rd.do`'s `rd_plot_*`.
3. **Date filter in `rd.do`**: `tc(31aug2023 00:00:00)` is in milliseconds and
   never matches a daily date. Ported as `date >= 2023-08-31`.
4. **Wrong estimate captured in `rd.do` (corrected)**: `h_main`, `tau_main`,
   `pv_main` were read after the *pre-window* rdrobust, so the "Main" row and
   the half/double-bandwidth checks used the pre-window fit. They now use the
   post-period fit; the pre-window fit is its own row.
5. **Placebo at cutoff 100**: `rd.do` restricted both placebos to `hi_tmax < 95`;
   cutoff 100 is then outside the data and rdrobust stops (r(125)). The
   cutoff-100 placebo now uses days with `hi_tmax >= 95`.
6. **Figures exported by hand** in the original (the draft loop was inside an
   unclosed comment; `descriptives` had no `graph export`). The R scripts save
   every figure, for all four outcomes and both samples (post-ordinance, full).
7. **Descriptives**: the overlaid-years legend referred to nonexistent plots,
   the calendar heatmap was a one-colour placeholder, and a leftover
   single-year plot was drawn. All fixed.
8. **Axis labels and cutoff line**: y-axes name the outcome; every RD plot has
   a dashed red cutoff line.
9. **"Post" is post-repeal, not post-ordinance**: San Antonio's ordinance took
   effect 2023-08-31 and HB 2127 (effective 2023-09-01; the State's appeal
   stayed the 2023-08-30 district-court ruling) pre-empted it the next day.
   The period from 2023-08-31 on is therefore the HB 2127 period. Titles, axis
   labels and table notes now say "after 2023-08-31 (HB 2127 period)", and the
   diff-in-disc coefficient is "Change in discontinuity, after vs before
   2023-08-31"; it compares periods and is not an ordinance effect. File names
   keep the `_post` suffix so existing Overleaf references still work.
10. **No control group (design note)**: the RD and diff-in-disc use San Antonio
    alone, so a change in the heat discontinuity after 2023-08-31 cannot be
    separated from other changes in TDI billing in late 2023. Treat them as
    descriptive heat-response evidence; the causal design is the ordinance
    event studies (next section).

Sample restrictions are unchanged: visits are missing outside billing coverage
and are dropped model by model, as in Stata.

## Ordinance event studies (the causal design)

Scripts: `build/build_es_panel.R` (ZCTA x day panel), `analysis/es_config.R`
(dates, windows, helpers), `analysis/event_study_ordinances.R` (estimation,
inference, figures, tables), `figures/es_raw_trends.R` (raw-trend companions).
All run from `analysis/run_san_antonio_rd.R`. Outputs: `output/figures/es_*`
and `output/tables/es_*` (`es_{e}_{o}.tex`, `es_{e}_{o}_coefs.csv`).
Outcomes are bill counts, not visits.

**Events and dates.** Read from `raw_dir/ordinances/Anti-deathstar_ordinances.xlsx`
(cells in the log): Austin 2010-07-29, Dallas adopted 2015-12-09 and effective
**2016-01-01** (the "2015" in CLAUDE.md is the adoption year), San Antonio
2023-08-31. HB 2127 took effect 2023-09-01.
- Dallas adoption: window -5 to +6 event-years, data to 2023-08-31.
- Repeal (Austin and Dallas treated): window -12 to +9 event-quarters from
  2020-09-01. One common date, so no staggered-timing problem.
- Austin's adoption is **not studied**: its ordinance took effect seven months
  after the data start, so there is no full pre-year.
- San Antonio is excluded from the treated and control groups (its ordinance,
  narrowed to city contractors, was in force for one day before HB 2127). Its
  ZCTAs appear only in a log-only sanity check.

**Geography.** ZCTA x day. Treatment is fixed at the event date: a ZCTA is
treated if it intersects the city that day (Dallas 88 ZCTAs in 2016, 89 in
2023; Austin 54). Annexation would have added 2 more Dallas ZCTAs (75040,
75054); they are not treated. ZCTAs in a treated city's CZ but outside the
city are dropped (buffer), as is the whole Austin CZ in the Dallas adoption
study. Controls: about 1,500 ZCTAs in 46 control CZs (1,509 adoption and 1,508 repeal in
the panel; 1,453-1,500 and 1,499 with data inside the windows). The 2020 ZCTA
vintage change adds 47 control ZCTAs from event-year 4 on in the adoption study;
treated ZCTAs are constant over event time. CZ-grain robustness uses the CZ
panel (one treated CZ for adoption, two for repeal) and is attenuated.

**Specifications.** ES-1 (level): `fepois(y ~ i(event_time, treated, ref = -1) |
zcta5 + date)`. ES-2 (heat): adds `i(event_time, treated x hot)` with
`zcta5^hot + date^hot` fixed effects; `hot` = heat index >= 95 F. Expected
signs, fixed before running: adoption negative, repeal positive. Robustness:
`log1p(y)` OLS, and temperature bins (below 80 F is the reference).
Standard errors are clustered by CZ as required, but there are only 1-2 treated
clusters, so they are unreliable.

**Inference.** The reliable p-value is randomization inference: the event is
re-assigned to each control CZ in turn (real treated and buffer ZCTAs
excluded), the model is re-estimated, and the average post-period coefficient is
compared with the actual one (grey band = placebo 5th-95th percentile). With 46
placebo CZs the smallest attainable p is 1/47 = 0.021. RI refits use ZCTA x
month (x hot) cells with a log(days) offset, for the actual and the placebos
alike (daily refits would take hours); the level estimate is identical at both
grains, the heat estimate is close but not identical. The pre-trend Wald test
uses ZCTA-clustered covariance, because the CZ-clustered covariance of the
treated coefficients is singular (all treated ZCTAs sit in one or two CZs);
there is also an RI pre-trend p. `fwildclusterboot` is not on CRAN, so no
wild-cluster bootstrap was run.

**What the results say (run of 2026-10-27; read before citing).**
- No post-period average is significant under randomization inference
  (smallest RI p = 0.23 across all 16 outcome x event combinations).
- Adoption: the hot-day coefficients are about zero, not negative as
  pre-specified. Repeal: hot-day point estimates are positive for three of four
  outcomes, as pre-specified, but RI p is 0.76-1.00.
- Identification checks do not all pass. The Dallas placebo-date check
  (fake adoption 3 years early) is clearly non-zero for institutional home-ZIP
  bills (level, t = 5.1), and several level pre-trend tests reject; professional
  home-ZIP bills pass the placebo-date check. The institutional adoption
  estimates should not be read as causal.
- The hot-day coefficients are erratic in quarters with few hot days (winter)
  and missing where there are none or no data (professional bills in 2020), and
  the equal-weight post average is sensitive to them. A seasonal restriction
  or hot-day-weighted average is a design question for the co-authors.
- Sanity check: San Antonio, treated in the repeal window, shows a similar
  positive level shift (0.036 and 0.049), so a common post-2023 shift in
  billing is plausible; the repeal level estimates cannot be separated from it.

## ZCTA DiD and monthly event studies (Dallas ordinance, HB 2127 repeal)

Plan: [PLAN_did_ordinances.md](PLAN_did_ordinances.md). Scripts:
`build/build_did_panel.R` (writes `intermediate_dir/did_zcta_panel.parquet`) and
`analysis/did_ordinances.R` (estimation, randomization inference, figures,
tables). Both are steps of `run_san_antonio_rd.R`. `did_ordinances.R` is slow
(randomization inference); run the benchmark first:
`did_mode <- "bench"; source("DeathStar/analysis/did_ordinances.R")`.

- **Designs:** Dallas ordinance (treated: Dallas ZCTAs on 2016-01-01; window
  2010-01-01 to 2023-08-31) and the repeal (treated: Dallas and Austin ZCTAs
  on 2023-08-31; window 2016-01-01 to 2026-02-20). ZIP 75054 is dropped.
  Controls are all ZCTAs outside the three cities (1,787); the no-suburbs
  robustness drops non-city ZCTAs in the Dallas, Austin and San Antonio CZs
  (1,506). San Antonio's 69 city ZCTAs are a falsification group for the repeal.
- **Models:** Poisson, ZCTA and date fixed effects, SE clustered by CZ.
  Regular DiD (treated x post) and monthly event studies (ends pooled at
  36 months), with quarterly event studies as robustness, as a level version;
  plus a heat version (temperature bins, ZCTA x bin and date x bin fixed
  effects) that is a DiD only. The heat event study is deferred (the reference
  month has no treated days in some bins; plan section 11.1) and is behind the
  `did_heat_es` switch. Institutional bills only (professional bills are
  missing in 2020).
- **Inference:** randomization inference over the 46 control CZs, month grain.
- **Outputs:** `output/figures/did_es_*`, `output/tables/did_es_*_coefs.csv`
  and `output/tables/did_{dallas,repeal}_{level,heat}.tex`.

## Coming from Box `Analysis/`

| Old (Box) | New (repo) |
|---|---|
| `Analysis/Code` | `DeathStar/{build,analysis,figures}` |
| `Analysis/Output` | `output/` |
| `Analysis/Data/Use` | `intermediate_dir` |
| `Analysis/Logs` | `intermediate_dir/logs` |

The old Box `Analysis/Code` is frozen: new work goes through GitHub. Stata
users can keep using Stata: see "Working in Stata" in the root README.

## Package versions used

R 4.6.1; rdrobust 4.1.1, rddensity 3.0, lpdensity 3.0.1, fixest 0.14.2, haven
2.5.5. `run_san_antonio_rd.R` writes the versions in use to
`intermediate_dir/logs/run_san_antonio_rd_versions.txt`.

## Verification against Stata (2026-10-27)

The co-authors' `.do` files were run in StataNow 19 MP (rdrobust 11.1.0,
rddensity 3.0, lpdensity 3.0.1, estout 3.34), in a scratch folder, in two
versions: `as_written` (only the changes needed to run) and `corrected`
(defects 3, 4 and 5 fixed as in R). Nothing from that run is committed.

| Check | Result |
|---|---|
| Input data: Stata 0a output vs the co-authors' `.dta` (20 variables, 290,080 rows) | identical; no data drift |
| Heat index (`hi_tmax`, `hi_tmean`, `tmax_f`, `tmean_f`, `dow`), R vs Stata | max abs diff 7e-13; identical NA patterns |
| Diff-in-disc tables (`rd_diff_in_disc_table`, `diff_in_disc_only`, `rd_diff_in_disc_summary`), 4 outcomes | identical to 3 decimals (max diff 0) |
| Console-only regressions (bandwidth loop, quadratic, FE, placebos), 4 outcomes | match to the six digits the R log prints |
| rdrobust (tau, robust SE, robust p, h, N), 8 specifications x 4 outcomes | N identical; other values within 6.4e-6 relative (largest on a near-zero tau) |
| Defects 1, 2, 6, 7, 8, 9 | checked by file list and figure titles, not numerically |

The rdrobust agreement is about 1e-6 to 1e-5, not machine precision. R uses
CRAN rdrobust 4.1.1 and Stata the SSC 11.1.0; CRAN has no newer release, so
the remaining difference is not something we can remove here.

Effect of the corrections on `rd.do` (visits_inst_fac; Stata, `as_written` vs
`corrected`): the "Main" row went from tau = 0.010 (the pre-window fit) to
5.155 (the post-period fit); the half and double bandwidth checks went from
h = 10.1 / 40.5 (half and double of the pre-window h of 20.2) to 7.9 / 31.6;
the cutoff-100 placebo failed with r(125) before and runs now. The
2023-08-31 filter in `rd.do` (defect 3) selected no observations as written,
so there is no "before" for it.

Figures: the file set has no blank or duplicate names. A side-by-side of
`rd_plot_visits_inst_fac_post.png` with the co-authors' version shows the same
bins, the same order-4 fit and the same jump at 95; differences are styling,
the red cutoff line, the descriptive y-label and the period in the title.
