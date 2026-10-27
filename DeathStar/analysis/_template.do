* ============================================================
* Script: _template.do
* Purpose: Starter script -- copy it, rename it, and replace the example
*          analysis with your own. Shows how to read shared data, and how to
*          write a figure and a table that Overleaf picks up automatically.
*          Stata counterpart of _template.R.
* Inputs:  clean_dir/tx_cz_daily_panel.parquet
* Outputs: output/figures/template_example.png
*          output/tables/template_example.tex
* Author: EK  Date: 2026-10-26
* ============================================================
*
* How to use:
*   1. Run  do "DeathStar/utils/stata_packages.do"  once per machine, then
*      cd to your clone of the repo (the do line below relies on it; the loader
*      also works from any subfolder of the clone).
*   2. Copy this file in the same folder, e.g. analysis/event_study_cz.do.
*   3. Update the header block above, and change the two output file names
*      below ("template_example" is never committed -- it's in .gitignore).
*   4. Never type a drive letter or a C:/Users/... path. Use $clean_dir,
*      $intermediate_dir, $output_dir and $logs only.

clear all
set more off

* Load this person's data folders (Box Drive, or config/paths.yaml if present).
do "DeathStar/utils/project_paths.do"

* ── 0. Paths ─────────────────────────────────────────────────────────────────
* Inputs come from $clean_dir (shared data in Box).
* Outputs go to $output_dir (this repo's output/ folder, read by Overleaf).
local panel_in   "$clean_dir/tx_cz_daily_panel.parquet"
local figure_out "$output_dir/figures/template_example.png"
local table_out  "$output_dir/tables/template_example.tex"

* ── 1. Read data ─────────────────────────────────────────────────────────────
* Column definitions: tx_cz_daily_panel_data_dictionary.txt in clean_dir.
pq use cz_id date tmax visits_inst_home inst_covered using "`panel_in'", clear

* ── 2. Analysis (example: visits by daily max temperature) ──────────────────
keep if inst_covered == 1
gen double tmax_f = tmax * 9 / 5 + 32
gen tmax_bin = irecode(tmax_f, 50, 60, 70, 80, 90, 100)
label define binlbl 0 "<50" 1 "50-59" 2 "60-69" 3 "70-79" 4 "80-89" 5 "90-99" 6 "100+"
label values tmax_bin binlbl

* ── 3. Figure -> output/figures/ ─────────────────────────────────────────────
* In Overleaf: \includegraphics[width=\linewidth]{template_example.png}
graph bar (mean) visits_inst_home, over(tmax_bin) ///
    ytitle("Institutional visits per CZ-day") b1title("Daily max temperature (F)")
graph export "`figure_out'", width(2100) replace

* ── 4. Table -> output/tables/ ───────────────────────────────────────────────
* In Overleaf: \input{template_example}
estpost tabstat visits_inst_home, by(tmax_bin) statistics(count mean) columns(statistics)
esttab using "`table_out'", replace booktabs nonumber noobs ///
    cells("count(fmt(%9.0fc)) mean(fmt(%9.3f))") ///
    collabels("CZ-days" "Mean visits") nomtitle

di as text "Wrote `figure_out' and `table_out'"
