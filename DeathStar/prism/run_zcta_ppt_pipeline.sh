#!/bin/bash
# run_zcta_ppt_pipeline.sh
# ============================================================
# Executes the Texas ZCTA x day precipitation pipeline (PRISM 800m
# ppt) in sequence, then merges it onto the existing ZCTA weather +
# health-visit panel. Run from the prism/ directory:
#   bash run_zcta_ppt_pipeline.sh
#
# Optional: pass a starting step to resume mid-pipeline
#   bash run_zcta_ppt_pipeline.sh 22     # start at step 22
#
# Step numbering matches PLAN_zcta_ppt.md §9. The smoke test
# (--smoke-test) is mandatory before the full step 21 download
# (plan §3.1) and is NOT run automatically by this script — run it
# by hand first and confirm it passes. Step 21's full run must be
# cost-approved before launching (plan §7 / project CLAUDE.md).
# ============================================================

set -euo pipefail

START_STEP=${1:-21}
LOGDIR="logs"
mkdir -p "$LOGDIR"

TIMESTAMP=$(date +"%Y%m%d_%H%M%S")
LOGFILE="$LOGDIR/zcta_ppt_pipeline_${TIMESTAMP}.log"

PY="Z:/ek559/nys_algal_bloom/NYS algal bloom/code2/Scripts/python.exe"

log() {
  echo "[$(date '+%Y-%m-%d %H:%M:%S')] $*" | tee -a "$LOGFILE"
}

log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
log "  Texas ZCTA Precipitation Pipeline (PRISM 800m) — $(date)"
log "  Starting from step $START_STEP"
log "  Log file: $LOGFILE"
log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"

# ── Step 21: Download + clip PRISM 800m ppt rasters ──────
if [ "$START_STEP" -le 21 ]; then
  log "▶ Step 21: Downloading + clipping PRISM 800m ppt rasters to Texas..."
  log "  (~4-8h at concurrency 2. Resumable — safe to interrupt."
  log "   Plan §3.1: run --smoke-test by hand first and confirm it passes."
  log "   Plan §7 / project CLAUDE.md: cost-approve before running standalone.)"
  "$PY" 21_download_clip_prism800_ppt.py --concurrency 2 2>&1 | tee -a "$LOGFILE"
  log "✓ Step 21 complete."
fi

# ── Step 22: Zonal extraction ────────────────────────────
if [ "$START_STEP" -le 22 ]; then
  log "▶ Step 22: Extracting zonal ppt statistics (ZCTA, month-stacked)..."
  "$PY" 22_extract_zcta_ppt.py --workers 4 2>&1 | tee -a "$LOGFILE"
  log "✓ Step 22 complete."
fi

# ── Step 23: Build standalone ppt panel ──────────────────
if [ "$START_STEP" -le 23 ]; then
  log "▶ Step 23: Assembling ZCTA precipitation panel..."
  "$PY" 23_build_zcta_ppt_panel.py 2>&1 | tee -a "$LOGFILE"
  log "✓ Step 23 complete."
fi

# ── Step 24: Merge onto health-visit panel ───────────────
if [ "$START_STEP" -le 24 ]; then
  log "▶ Step 24: Merging ppt into ZCTA weather+health panel..."
  "$PY" 24_merge_ppt_into_panel.py 2>&1 | tee -a "$LOGFILE"
  log "✓ Step 24 complete."
fi

# ── Step 25: Validate ─────────────────────────────────────
if [ "$START_STEP" -le 25 ]; then
  log "▶ Step 25: Validating ZCTA precipitation panel..."
  "$PY" 25_validate_zcta_ppt.py 2>&1 | tee -a "$LOGFILE"
  log "✓ Step 25 complete."
fi

log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
log "  ✓ ZCTA precipitation pipeline complete!"
log "  Output: clean_data/tx_zcta_daily_panel_ppt.csv (.parquet)"
log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
