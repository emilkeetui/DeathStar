* ============================================================
* Script: stata_packages.do
* Purpose: Install the user-written Stata packages this project needs,
*          skipping any that are already installed.
* Inputs:  none (downloads from SSC / GitHub)
* Outputs: packages in your Stata PLUS folder; prints `which` for each so the
*          versions show up in your log
* Author: EK  Date: 2026-10-26
* ============================================================
*
* Run once per machine:   do "DeathStar/utils/stata_packages.do"
*
* SSC cannot pin versions: you get whatever is current when you install. The
* `which` lines at the end record what you got -- keep them in your log if you
* need to compare results across machines.
*
* pq needs Stata 16+ with Python and the pyarrow package available to Stata
* (see `help python` and `help pq`).

* package ; command to test ; installer
local ssc_pkgs "pq rdrobust rddensity estout reghdfe ftools"

foreach p of local ssc_pkgs {
    capture which `p'
    if _rc != 0 {
        di as text "Installing `p' from SSC ..."
        ssc install `p', replace
    }
}

* lpdensity comes from the nppackages GitHub, as in the co-authors' header.
capture which lpdensity
if _rc != 0 {
    di as text "Installing lpdensity from GitHub ..."
    net install lpdensity, from("https://raw.githubusercontent.com/nppackages/lpdensity/main/stata") replace
}

di as text _n "Installed versions:"
foreach p in pq rdrobust rddensity lpdensity estout reghdfe ftools {
    capture noisily which `p'
}
