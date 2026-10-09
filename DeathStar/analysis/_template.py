"""
============================================================
Script: _template.py
Purpose: Starter script — copy it, rename it, and replace the example
         analysis with your own. Shows how to read shared data, and how to
         write a figure and a table that Overleaf picks up automatically.
Inputs:  clean_dir/tx_cz_daily_panel.parquet
Outputs: output/figures/template_example.png
         output/tables/template_example.tex
Author: EK  Date: 2026-10-09
============================================================

How to use:
  1. Copy this file in the same folder, e.g. analysis/event_study_cz.py.
  2. Update the header block above, and change the two output file names
     below ("template_example" is never committed — it's in .gitignore).
  3. Never type a drive letter or a C:/Users/... path. Use paths[...] only.
  4. Run from anywhere:  python DeathStar/analysis/event_study_cz.py
"""

import os
import sys
from pathlib import Path

# Load this person's data folders (Box Drive, or config/paths.yaml if present).
sys.path.insert(0, str(Path(os.path.abspath(__file__)).parents[1] / "utils"))
from project_paths import load_paths

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import pandas as pd

paths = load_paths()

# ── 0. Paths ──────────────────────────────────────────────────────────────────
# Inputs come from paths["clean_dir"] (shared data in Box).
# Outputs go to paths["output_dir"] (this repo's output/ folder, read by Overleaf).

panel_in = Path(paths["clean_dir"]) / "tx_cz_daily_panel.parquet"
figure_out = Path(paths["output_dir"]) / "figures" / "template_example.png"
table_out = Path(paths["output_dir"]) / "tables" / "template_example.tex"

# ── 1. Read data ──────────────────────────────────────────────────────────────
# Column definitions: tx_cz_daily_panel_data_dictionary.txt in clean_dir.

panel = pd.read_parquet(
    panel_in, columns=["cz_id", "date", "tmax", "visits_inst_home", "inst_covered"]
)

# ── 2. Analysis (example: visits by daily max temperature) ───────────────────

panel = panel[panel["inst_covered"]].copy()
panel["tmax_f"] = panel["tmax"] * 9 / 5 + 32
panel["tmax_bin"] = pd.cut(
    panel["tmax_f"], bins=[-float("inf"), 50, 60, 70, 80, 90, 100, float("inf")], right=False
)
by_temp = (
    panel.groupby("tmax_bin", observed=True)
    .agg(n_cz_days=("cz_id", "size"), mean_visits=("visits_inst_home", "mean"))
    .reset_index()
)

# ── 3. Figure → output/figures/ ───────────────────────────────────────────────
# In Overleaf: \includegraphics[width=\linewidth]{template_example.png}

fig, ax = plt.subplots(figsize=(6, 4))
ax.bar(by_temp["tmax_bin"].astype(str), by_temp["mean_visits"])
ax.set_xlabel("Daily max temperature (°F)")
ax.set_ylabel("Institutional visits per CZ-day")
fig.tight_layout()
fig.savefig(figure_out, dpi=300)

# ── 4. Table → output/tables/ ─────────────────────────────────────────────────
# In Overleaf: \input{template_example}

by_temp.assign(tmax_bin=by_temp["tmax_bin"].astype(str)).rename(
    columns={"tmax_bin": "Max temp (F)", "n_cz_days": "CZ-days", "mean_visits": "Mean visits"}
).to_latex(table_out, index=False, float_format="%.3f")

print(f"Wrote {figure_out} and {table_out}")
