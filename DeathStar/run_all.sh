#!/bin/bash
# run_all.sh
# ============================================================
# Rebuilds everything from raw data to the San Antonio RD outputs, in order:
#   run_pipeline.sh (01-06) -> run_zcta_pipeline.sh (10-17) -> 18, 19
#   -> 30-34 (city geographies and indicators) -> run_san_antonio_rd.R
#   (San Antonio RD, then the ordinance event studies and the ZCTA DiD /
#   monthly event studies of analysis/PLAN_did_ordinances.md; needs
#   raw_dir/ordinances/Anti-deathstar_ordinances.xlsx)
# Run from the DeathStar/ code folder (the one containing this file):
#   bash run_all.sh
#
# Optional: pass a starting stage to resume
#   bash run_all.sh 18     # stages: 1 (weather) 10 (zcta) 18 30 40 (RD analysis)
#
# This takes many hours and reads the 52M-row claims data (step 15). Get a cost
# estimate and approval before a full run. Existing clean files are never
# overwritten unless you opt in:  FORCE=1 bash run_all.sh 18
# Python: set PYTHON to override the interpreter.
# ============================================================

set -euo pipefail

START_STAGE=${1:-1}
FORCE=${FORCE:-0}
HERE="$(cd "$(dirname "$0")" && pwd)"
LOGDIR="$HERE/prism/logs"
mkdir -p "$LOGDIR"
LOGFILE="$LOGDIR/run_all_$(date +"%Y%m%d_%H%M%S").log"
PY="${PYTHON:-Z:/ek559/nys_algal_bloom/NYS algal bloom/code2/Scripts/python.exe}"
RSCRIPT="${RSCRIPT:-Rscript}"
FORCE_ARG=""; [ "$FORCE" != "0" ] && FORCE_ARG="--force"

log() { echo "[$(date '+%Y-%m-%d %H:%M:%S')] $*" | tee -a "$LOGFILE"; }

if [ "$START_STAGE" -le 1 ]; then
  log "▶ Stage 1: CZ/county weather pipeline (steps 01-06)"
  (cd "$HERE/prism" && bash run_pipeline.sh) 2>&1 | tee -a "$LOGFILE"
fi

if [ "$START_STAGE" -le 10 ]; then
  log "▶ Stage 10: ZCTA weather and health pipeline (steps 10-17)"
  (cd "$HERE/prism" && FORCE="$FORCE" bash run_zcta_pipeline.sh) 2>&1 | tee -a "$LOGFILE"
fi

if [ "$START_STAGE" -le 18 ]; then
  log "▶ Steps 18-19: CZ health panel and validation"
  (cd "$HERE/prism" && "$PY" 18_build_cz_health_panel.py $FORCE_ARG && "$PY" 19_validate_cz_health_panel.py) 2>&1 | tee -a "$LOGFILE"
fi

if [ "$START_STAGE" -le 30 ]; then
  # Step 34 modifies the CZ/ZCTA panels in place, so it must re-run after any
  # panel rebuild (stage 18 above rebuilds the CZ panel without the city flags).
  log "▶ Steps 30-34: city geographies and indicators"
  (cd "$HERE/prism" && "$PY" 30_get_city_boundaries.py && "$PY" 31_assign_city_geographies.py \
     && "$PY" 32_validate_city_geographies.py && "$PY" 33_build_city_indicators.py \
     && "$PY" 34_join_city_indicators.py --force) 2>&1 | tee -a "$LOGFILE"
fi

if [ "$START_STAGE" -le 40 ]; then
  log "▶ Stage 40: San Antonio RD analysis and ordinance event studies (R)"
  (cd "$HERE/.." && "$RSCRIPT" DeathStar/analysis/run_san_antonio_rd.R) 2>&1 | tee -a "$LOGFILE"
fi

log "✓ run_all complete."
