* ============================================================
* Script: project_paths.do
* Purpose: Load this person's data locations from config/paths.yaml so the
*          same code runs on the Z: drive, Box Drive, or anywhere else.
*          Stata counterpart of project_paths.R / project_paths.py.
* Inputs:  config/paths.yaml (optional, gitignored; copy from
*            config/paths_template.yaml) -- without it, data is read from
*            Box Drive's default location, <home>/Box/Death star/Data
* Outputs: globals $repo_root $output_dir $raw_dir $intermediate_dir
*          $clean_dir $logs, plus $prism_raw_dir $prism800_dir $box_dir when
*          set; the program check_paths
* Author: EK  Date: 2026-10-26
* ============================================================
*
* Usage: at the top of any .do file, run from anywhere inside the clone
* (the loader searches upward for the repo root):
*
*   do "DeathStar/utils/project_paths.do"
*
* If your working directory is a subfolder, use the relative path to this file
* or cd to the repo root first. Then read data with e.g.
*   pq use "$clean_dir/tx_cz_daily_panel.parquet", clear
* and write output with e.g.
*   graph export "$output_dir/figures/x.png", replace
*
* To check your setup:  do "DeathStar/utils/project_paths.do"  then  check_paths
*
* Testing switch: set  global paths_file "<path>"  before the do call to read
* paths.yaml from somewhere else (e.g. a nonexistent file, to test the Box
* fallback).

* ── Repo root: walk up from the working directory ───────────────────────────
local root = subinstr(c(pwd), "\", "/", .)
local found = 0
while `found' == 0 {
    capture confirm file "`root'/config/paths_template.yaml"
    if _rc == 0 {
        local found = 1
    }
    else {
        local parent = regexr("`root'", "/[^/]*$", "")
        if "`parent'" == "`root'" | "`parent'" == "" {
            continue, break
        }
        local root "`parent'"
    }
}
if `found' == 0 {
    di as error "Could not find the repo root. Set your working directory to the " ///
        "DeathStar repo (cd to your clone) before running this file."
    exit 601
}
global repo_root "`root'"

* ── config/paths.yaml ───────────────────────────────────────────────────────
if `"$paths_file"' == "" global paths_file "$repo_root/config/paths.yaml"
local keys raw_dir intermediate_dir clean_dir prism_raw_dir prism800_dir box_dir
foreach k of local keys {
    local v_`k' ""
}
capture confirm file `"$paths_file"'
global paths_source "Box Drive default (no config/paths.yaml)"
if _rc == 0 {
    global paths_source `"$paths_file"'
    tempname fh
    file open `fh' using `"$paths_file"', read text
    file read `fh' line
    while r(eof) == 0 {
        local l = strtrim(`"`macval(line)'"')
        if substr(`"`l'"', 1, 1) != "#" & `"`l'"' != "" {
            if regexm(`"`l'"', `"^([a-z0-9_]+):[ ]*"?([^"#]*)"?"') {
                local key = regexs(1)
                local val = strtrim(regexs(2))
                local val = subinstr(`"`val'"', "\", "/", .)
                while substr(`"`val'"', -1, 1) == "/" & length(`"`val'"') > 1 {
                    local val = substr(`"`val'"', 1, length(`"`val'"') - 1)
                }
                local v_`key' `"`val'"'
            }
        }
        file read `fh' line
    }
    file close `fh'
}

* ── Box Drive fallback, key by key ──────────────────────────────────────────
if "`c(os)'" == "Windows" {
    local home : environment USERPROFILE
}
else {
    local home : environment HOME
}
local home = subinstr(`"`home'"', "\", "/", .)
local box ""
foreach cand in "`home'/Box/Death star/Data" "`home'/Library/CloudStorage/Box-Box/Death star/Data" {
    if "`box'" == "" {
        mata: st_local("ok", strofreal(direxists(st_local("cand"))))
        if "`ok'" == "1" local box "`cand'"
    }
}
if "`box'" != "" {
    if `"`v_raw_dir'"'          == "" local v_raw_dir          "`box'/Raw"
    if `"`v_intermediate_dir'"' == "" local v_intermediate_dir "`box'/Intermediate"
    if `"`v_clean_dir'"'        == "" local v_clean_dir        "`box'/Clean"
}
local missing ""
foreach k in raw_dir intermediate_dir clean_dir {
    if `"`v_`k''"' == "" local missing "`missing' `k'"
}
if "`missing'" != "" {
    di as error "Could not find the project data. Either install Box Drive (so that " ///
        "'Box/Death star/Data' exists in your home folder), or copy " ///
        "config/paths_template.yaml to config/paths.yaml and set:`missing'"
    exit 601
}

* ── Globals (forward slashes throughout) ────────────────────────────────────
foreach k in raw_dir intermediate_dir clean_dir {
    global `k' `"`v_`k''"'
}
foreach k in prism_raw_dir prism800_dir box_dir {
    if `"`v_`k''"' != "" global `k' `"`v_`k''"'
}
global output_dir "$repo_root/output"
global logs       "$intermediate_dir/logs"

* ── Output and log folders (never anything under $raw_dir) ──────────────────
capture mkdir "$output_dir"
capture mkdir "$output_dir/figures"
capture mkdir "$output_dir/tables"
capture mkdir "$intermediate_dir"
capture mkdir "$logs"

* ── check_paths: counterpart of R's check_paths() ───────────────────────────
capture program drop check_paths
program define check_paths
    di as text "Repo root: $repo_root"
    di as text "Paths from: $paths_source" _n
    foreach k in raw_dir intermediate_dir clean_dir prism_raw_dir prism800_dir box_dir output_dir logs {
        if `"${`k'}"' == "" {
            di as text "  [ -- ]     " %-17s "`k'" " (not set)"
        }
        else {
            mata: st_local("ok", strofreal(direxists(st_global("`k'"))))
            if "`ok'" == "1" di as text "  [ ok  ]    " %-17s "`k'" " ${`k'}"
            else             di as text "  [MISSING]  " %-17s "`k'" " ${`k'}"
        }
    }
end
