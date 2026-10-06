#!/bin/bash
# run_zcta_pipeline.sh
# ============================================================
# Executes the Texas ZCTA x day pipeline end to end: PRISM 800m
# weather (all five variables, precipitation included) and then the
# health-visit join that produces the deliverable panel. Run from the
# prism/ directory:
#   bash run_zcta_pipeline.sh
#
# Optional: pass a starting step to resume mid-pipeline
#   bash run_zcta_pipeline.sh 13     # start at step 13
#
# This mirrors the commuting-zone pipeline (run_pipeline.sh -> steps
# 01-06, then 15/18/19): one download, one extraction, one weather
# panel, one health join. Precipitation is NOT a separate pass —
# prism800.variables carries ppt alongside tmax/tmin/tmean/tdmean, so
# every step below handles it in the same sweep as temperature.
#
# Step numbering matches PLAN_zcta_panel.md §8. Step 11 must run
# before step 12 but is independent of step 10 — run 11 first and
# confirm the ~1,989 ZCTA count before committing to the ~26-hour
# step 10 download (plan §9.4: report cost estimate and get
# approval before launching step 10).
#
# Before a first full step 10 run, run the smoke test by hand and
# confirm it passes — in particular that a dry ppt day survives the
# per-variable min_zip_mb floor:
#   "$PY" 10_download_clip_prism800.py --smoke-test
#
# Steps 15-17 are the health-visit half. Step 15 reads the full TDI
# claims files and is shared with the CZ pipeline — if its output
# (visit_counts_long.parquet) is already current, start at 16.
#
# Step 16 refuses by default to overwrite an existing deliverable panel
# (.claude/CLAUDE.md: never replace a clean_data/ file implicitly). When
# you are deliberately rebuilding it, opt in:
#   FORCE=1 bash run_zcta_pipeline.sh 13
# ============================================================

set -euo pipefail

START_STEP=${1:-11}
FORCE=${FORCE:-0}
LOGDIR="logs"
mkdir -p "$LOGDIR"

TIMESTAMP=$(date +"%Y%m%d_%H%M%S")
LOGFILE="$LOGDIR/zcta_pipeline_${TIMESTAMP}.log"

# Python interpreter: set PYTHON to override (teammates), e.g.
#   PYTHON=python bash run_zcta_pipeline.sh
PY="${PYTHON:-Z:/ek559/nys_algal_bloom/NYS algal bloom/code2/Scripts/python.exe}"

log() {
  echo "[$(date '+%Y-%m-%d %H:%M:%S')] $*" | tee -a "$LOGFILE"
}

log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
log "  Texas ZCTA Weather + Health Pipeline (PRISM 800m) — $(date)"
log "  Starting from step $START_STEP"
if [ "$FORCE" != "0" ]; then
  log "  FORCE=1 — step 16 will overwrite the existing deliverable panel"
fi
log "  Log file: $LOGFILE"
log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"

# ── Step 11: Build ZCTA shapefiles ───────────────────────
if [ "$START_STEP" -le 11 ]; then
  log "▶ Step 11: Building Texas ZCTA shapefiles (two eras)..."
  "$PY" 11_get_zctas.py 2>&1 | tee -a "$LOGFILE"
  log "✓ Step 11 complete."
fi

# ── Step 10: Download + clip PRISM 800m rasters ──────────
if [ "$START_STEP" -le 10 ] || [ "$START_STEP" -eq 10 ]; then
  log "▶ Step 10: Downloading + clipping PRISM 800m rasters to Texas..."
  log "  (5 variables incl. ppt. ~30h serial / ~15-18h at concurrency 2."
  log "   Resumable — safe to interrupt. Run --smoke-test by hand first."
  log "   Per plan §9.4, this must be cost-approved before running standalone.)"
  "$PY" 10_download_clip_prism800.py --concurrency 2 2>&1 | tee -a "$LOGFILE"
  log "✓ Step 10 complete."
fi

# ── Step 12: Zonal extraction ────────────────────────────
if [ "$START_STEP" -le 12 ]; then
  log "▶ Step 12: Extracting zonal weather statistics (ZCTA, month-stacked)..."
  log "  (~2.5h at 4 parallel workers, all 5 variables.)"
  "$PY" 12_extract_zcta_weather.py --workers 4 2>&1 | tee -a "$LOGFILE"
  log "✓ Step 12 complete."
fi

# ── Step 13: Build ZCTA weather panel ─────────────────────
if [ "$START_STEP" -le 13 ]; then
  log "▶ Step 13: Assembling ZCTA weather panel dataset..."
  "$PY" 13_build_zcta_panel.py 2>&1 | tee -a "$LOGFILE"
  log "✓ Step 13 complete."
fi

# ── Step 14: Validate weather panel ───────────────────────
if [ "$START_STEP" -le 14 ]; then
  log "▶ Step 14: Validating ZCTA weather panel..."
  "$PY" 14_validate_zcta_panel.py 2>&1 | tee -a "$LOGFILE"
  log "✓ Step 14 complete."
fi

# ── Step 15: Aggregate TDI health visits ──────────────────
# Step 15 reads the full TDI claims files and depends on nothing upstream
# of itself, so a weather-panel rebuild does not invalidate its output.
# It also hard-stops if that output already exists. Run it only when the
# counts are genuinely missing, or when explicitly started at step 15.
COUNTS_PARQUET=$("$PY" -c "import sys; sys.path.insert(0, '../utils'); from project_paths import load_config; print(load_config()['output_health']['counts_parquet'])")
if [ "$START_STEP" -le 15 ]; then
  if [ "$START_STEP" -eq 15 ] || [ ! -f "$COUNTS_PARQUET" ]; then
    log "▶ Step 15: Aggregating TDI health-visit counts (zip5 x day)..."
    log "  (Reads the full claims files; shared with the CZ pipeline.)"
    STEP15_ARGS=""
    if [ "$FORCE" != "0" ] && [ -f "$COUNTS_PARQUET" ]; then
      STEP15_ARGS="--force"
    fi
    "$PY" 15_aggregate_health_visits.py $STEP15_ARGS 2>&1 | tee -a "$LOGFILE"
    log "✓ Step 15 complete."
  else
    log "⏭ Step 15: visit counts already built, skipping."
    log "   (Start explicitly at 15 to rebuild them.)"
  fi
fi

# ── Step 16: Build the deliverable ZCTA panel ─────────────
if [ "$START_STEP" -le 16 ]; then
  log "▶ Step 16: Joining health visits onto the ZCTA weather panel..."
  STEP16_ARGS=""
  if [ "$FORCE" != "0" ]; then
    STEP16_ARGS="--force"
  else
    log "  (Refuses to overwrite an existing panel — re-run with FORCE=1 to rebuild.)"
  fi
  "$PY" 16_build_zcta_health_panel.py $STEP16_ARGS 2>&1 | tee -a "$LOGFILE"
  log "✓ Step 16 complete."
fi

# ── Step 17: Validate the deliverable panel ───────────────
if [ "$START_STEP" -le 17 ]; then
  log "▶ Step 17: Validating ZCTA health-visit panel..."
  "$PY" 17_validate_zcta_health_panel.py 2>&1 | tee -a "$LOGFILE"
  log "✓ Step 17 complete."
fi

log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
log "  ✓ ZCTA pipeline complete!"
log "  Weather panel : clean_data/tx_zcta_daily_weather.csv (.parquet)"
log "  Deliverable   : clean_data/tx_zcta_daily_panel.parquet"
log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
