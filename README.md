# Municipal Heat Ordinances & Worker Health in Texas

Effects of city worker heat ordinances (Austin, Dallas, San Antonio) and their
statewide repeal by Texas HB 2127 on workers' compensation medical claims.

## Where things live

| What | Where | Notes |
|---|---|---|
| Code | **This repo**, `DeathStar/` | Everyone commits here through pull requests |
| Tables & figures | **This repo**, `output/` | Written only by scripts; committed with the code that made them |
| Paper & proposals | **This repo**, `writing/` | Edited in Overleaf, which syncs with this repo |
| Data | **Box**, `Death star/Data/` | Never in git. See [DATA.md](DATA.md) for what's there |
| Literature, admin | **Box** | |

```
DeathStar/                 ← this repo
├── config/
│   ├── paths_template.yaml   copy to paths.yaml and fill in (paths.yaml is not committed)
├── DeathStar/             code
│   ├── build/             data cleaning
│   ├── prism/             weather + health panel pipeline (see prism/README.md)
│   ├── analysis/          regressions
│   ├── figures/           plots and summary tables
│   └── utils/             project_paths.R / .py (path loader), sync_to_box.ps1
├── output/
│   ├── tables/            .tex / .csv
│   └── figures/           .png / .pdf
├── writing/               LaTeX — edited in Overleaf
└── DATA.md                data inventory and change log
```

---

## One-time setup

1. **Accept the invites** to this GitHub repo and to the Overleaf project.
2. **Install** [Git](https://git-scm.com/downloads), [GitHub Desktop](https://desktop.github.com/)
   (easiest way to use git), R and/or Python, and [Box Drive](https://www.box.com/drive).
3. **Clone the repo.** GitHub Desktop → File → Clone repository →
   `emilkeetui/DeathStar`. Put it in a normal local folder, **not inside Box**.
4. **Make the data available offline.** In File Explorer, open
   `Box/Death star/Data`, right-click `Clean` → *Make available offline*.
5. **Tell the code where your data is.** Copy `config/paths_template.yaml` to
   `config/paths.yaml` and set the three required paths to your Box Drive
   folders, with forward slashes:
   ```yaml
   raw_dir:          "C:/Users/abc123/Box/Death star/Data/Raw"
   intermediate_dir: "C:/Users/abc123/Box/Death star/Data/Intermediate"
   clean_dir:        "C:/Users/abc123/Box/Death star/Data/Clean"
   ```
6. **Check it.** With the repo as your working directory (in RStudio, File →
   New Project → Existing Directory → the repo folder):
   ```r
   source("DeathStar/utils/project_paths.R"); check_paths()
   ```
   or `python DeathStar/utils/project_paths.py`. Every folder should say `ok`.
7. **Install packages:** `Rscript DeathStar/prism/packages.R` and/or
   `pip install -r DeathStar/prism/requirements.txt`.

## Writing code that runs for everyone

Never type a drive letter. Start R scripts with:

```r
# Locate the repo root and load this person's data paths (config/paths.yaml)
.root <- normalizePath(getwd(), "/")
while (!file.exists(file.path(.root, "config/paths_template.yaml")) &&
       dirname(.root) != .root) .root <- dirname(.root)
source(file.path(.root, "DeathStar/utils/project_paths.R"))

panel <- arrow::read_parquet(file.path(paths$clean_dir, "tx_cz_daily_panel.parquet"))
ggsave(file.path(paths$output_dir, "figures/my_plot.png"))
```

Python:

```python
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "utils"))
from project_paths import load_paths

paths = load_paths()
df = pd.read_parquet(f"{paths['clean_dir']}/tx_cz_daily_panel.parquet")
```

`paths$clean_dir` is the Z: drive for one person and Box Drive for another —
the script is the same.

---

## Day to day

**Code** (`main` is protected — all changes go through a pull request)
1. GitHub Desktop: *Fetch origin* → *Pull* to get the latest `main`.
2. *Current branch* → *New branch*, named for the task (`event-study-cz`).
3. Edit and run. If a script changes a table or figure, commit the regenerated
   `output/` files **in the same commit** as the code.
4. *Push origin* → *Create Pull Request*. A teammate reviews (ideally runs it)
   and merges. Delete the branch.

**Writing** (in Overleaf)
1. Before writing: Menu → GitHub → *Pull GitHub changes into Overleaf* (gets
   the latest tables and figures).
2. After writing: Menu → GitHub → *Push Overleaf changes to GitHub*.
3. Edit `.tex` files **only in Overleaf**, never locally.
4. Tables and figures come straight from `output/` — `\includegraphics{claims_seasonal.png}`,
   `\input{heat_claims_summary}`. Never upload copies to Overleaf.
   Images no script makes go in `writing/figures_static/`.

**Data**
- Need a dataset you don't have? Check [DATA.md](DATA.md) and Box first.
- Built a dataset others need? Upload it to the matching Box folder, keeping
  the same name if it replaces an old one, and add a line to the change log in
  [DATA.md](DATA.md) (in a pull request).
- Never edit Box data by hand, and never put data in git or Overleaf. Anything
  in `output/` must be aggregated — no individual claims or small cells.

## Three rules

1. Box data is never edited in place.
2. Tables and figures only come from scripts.
3. `.tex` files are only edited in Overleaf.
