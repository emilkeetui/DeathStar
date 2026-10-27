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

Sample restrictions are unchanged: visits are missing outside billing coverage
and are dropped model by model, as in Stata.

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
2.5.5. The R outputs have not been compared numerically against a Stata run;
the port follows the co-authors' `.do` files by reading. `run_san_antonio_rd.R` writes the versions in use to
`intermediate_dir/logs/run_san_antonio_rd_versions.txt`.
