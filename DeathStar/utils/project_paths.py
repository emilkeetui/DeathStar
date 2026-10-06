"""
============================================================
Script: project_paths.py
Purpose: Load this person's data locations from config/paths.yaml so the
         same code runs on the Z: drive, Box Drive, or anywhere else.
Inputs:  config/paths.yaml (gitignored; copy from config/paths_template.yaml)
         DeathStar/prism/config.yaml (pipeline config with {placeholders})
Outputs: REPO_ROOT, load_paths(), load_config()
Author: EK  Date: 2026-10-06
============================================================

Usage from a script in DeathStar/<subfolder>/:

    import sys
    from pathlib import Path
    sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "utils"))
    from project_paths import load_config, load_paths

    cfg = load_config()      # prism/config.yaml with placeholders filled in
    paths = load_paths()     # {"raw_dir": ..., "clean_dir": ..., "output_dir": ...}

Run this file directly to check your setup:

    python DeathStar/utils/project_paths.py
"""

import os
from pathlib import Path

import yaml

# abspath, not resolve(): resolve() turns a mapped drive (Z:) into its UNC path.
REPO_ROOT = Path(os.path.abspath(__file__)).parents[2]
PATHS_YAML = REPO_ROOT / "config" / "paths.yaml"
TEMPLATE_YAML = REPO_ROOT / "config" / "paths_template.yaml"
PIPELINE_CONFIG = REPO_ROOT / "DeathStar" / "prism" / "config.yaml"

REQUIRED_KEYS = ["raw_dir", "intermediate_dir", "clean_dir"]
OPTIONAL_KEYS = ["prism_raw_dir", "prism800_dir", "r_lib"]


def load_paths() -> dict:
    """Return this person's data folders, plus repo_dir and output_dir."""
    if not PATHS_YAML.exists():
        raise FileNotFoundError(
            f"{PATHS_YAML} not found. Copy {TEMPLATE_YAML.name} to paths.yaml "
            "in the config/ folder and set your data locations."
        )
    with open(PATHS_YAML) as f:
        paths = yaml.safe_load(f) or {}

    missing = [k for k in REQUIRED_KEYS if not paths.get(k)]
    if missing:
        raise KeyError(f"config/paths.yaml is missing required key(s): {missing}")

    # Forward slashes only: values are pasted into double-quoted YAML strings
    # in config.yaml, where a backslash would start an escape sequence.
    paths = {k: str(v).replace("\\", "/").rstrip("/") for k, v in paths.items() if v}
    paths["repo_dir"] = REPO_ROOT.as_posix()
    paths["output_dir"] = (REPO_ROOT / "output").as_posix()
    return paths


def load_config(config_path: Path = PIPELINE_CONFIG) -> dict:
    """Read a YAML config, replacing {raw_dir}, {clean_dir}, etc. with this
    person's paths. Other braces in the file (e.g. {year}) are left alone."""
    text = Path(config_path).read_text(encoding="utf-8")
    for key, value in load_paths().items():
        text = text.replace("{" + key + "}", value)
    return yaml.safe_load(text)


if __name__ == "__main__":
    paths = load_paths()
    print(f"Repo root: {REPO_ROOT}\n")
    for key in REQUIRED_KEYS + OPTIONAL_KEYS + ["output_dir"]:
        if key not in paths:
            print(f"  [ -- ]  {key:17s} (not set)")
            continue
        ok = Path(paths[key]).is_dir()
        print(f"  [{' ok ' if ok else 'MISSING'}]  {key:17s} {paths[key]}")

    clean = Path(paths["clean_dir"])
    if clean.is_dir():
        files = sorted(p.name for p in clean.iterdir() if p.is_file())
        print(f"\n{len(files)} files in clean_dir:")
        for name in files:
            print(f"    {name}")
