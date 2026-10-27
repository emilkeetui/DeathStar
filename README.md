# Municipal Heat Ordinances & Worker Health in Texas

Effects of city worker heat ordinances (Austin, Dallas, San Antonio) and their
statewide repeal by Texas HB 2127 on workers' compensation medical claims.

This README is the manual for working on the project: one-time setup, how to
write code that runs on everyone's computer, and the daily routine for code,
data and the paper. If you have never used git, read it top to bottom once.
After that, [Day to day](#day-to-day) and [When something goes wrong](#when-something-goes-wrong)
are the parts you'll come back to.

## Where things live

| What | Where | Who changes it, and how |
|---|---|---|
| Code | **This GitHub repo**, `DeathStar/` | Everyone, through pull requests |
| Tables & figures | **This repo**, `output/` | Only scripts write here. Committed with the code that made them |
| Paper & proposals | **This repo**, `writing/` | Edited in Overleaf, which syncs with this repo |
| Data | **Box**, `Death star/Data/` | Never in git. See [DATA.md](DATA.md) for what's there |
| Literature, admin | **Box** | |

Why the split: **git** keeps the history of every code change and lets
several people edit the same scripts without overwriting each other. Data is
too big and too confidential for git, so it lives in **Box**. The paper reads
tables and figures straight from `output/`, so a re-run script updates the
paper without anyone uploading files to Overleaf.

```
DeathStar/                    ← this repo (the folder you clone)
├── DeathStar.Rproj           open this in RStudio
├── config/
│   └── paths_template.yaml   only needed if your data isn't in Box Drive (see step 5)
├── DeathStar/                code
│   ├── build/                data cleaning
│   ├── prism/                weather + health panel pipeline (see prism/README.md)
│   ├── analysis/             regressions — start from _template.R / _template.py
│   ├── figures/              plots and summary tables
│   └── utils/                project_paths.R / .py (finds the data), sync_to_box.ps1
├── output/
│   ├── tables/               .tex / .csv   ← Overleaf reads these
│   └── figures/              .png / .pdf   ← Overleaf reads these
├── writing/                  LaTeX — edited in Overleaf only
└── DATA.md                   data inventory and change log
```

---

## One-time setup

Takes about 30 minutes. Do the steps in order.

### 1. Accounts

- Make a free [GitHub](https://github.com/signup) account if you don't have
  one, and send your username to Emil. Accept the email invite to the
  `emilkeetui/DeathStar` repo.
- Accept the invite to the shared Box folder **Death star**.
- Accept the invite to the Overleaf project. In Overleaf, open **Account →
  Account Settings → Integrations** and **link your GitHub account**. You need
  this to pull and push the GitHub sync.

### 2. Install

- [GitHub Desktop](https://desktop.github.com/). This is how you'll use git;
  no command line needed. Sign in with your GitHub account when it asks.
- [Box Drive](https://www.box.com/drive). Install it in the default location
  and sign in. Box then appears as a folder on your computer
  (`C:\Users\<you>\Box` on Windows).
- **R** users: [R](https://cran.r-project.org/) and [RStudio](https://posit.co/download/rstudio-desktop/).
- **Python** users: Python 3.10 or newer.

### 3. Clone the repo (get your own copy of the code)

GitHub Desktop → **File → Clone repository** → pick `emilkeetui/DeathStar` →
choose a local folder, e.g. `C:\Users\<you>\Documents\GitHub\DeathStar`.

Put it in a normal local folder, **not inside Box, OneDrive or Dropbox**.
Their syncing corrupts git folders.

### 4. Make the data available on your computer

In File Explorer open `Box\Death star\Data`, right-click **Clean** → **Make
available offline**. Do the same for any other folder you'll read from, such
as `Intermediate` or `Raw`. Without this, Box downloads each file the first
time a script opens it, which is slow for large files.

### 5. Tell the code where your data is (usually nothing to do)

The code finds your data on its own if Box Drive is in its default location.
It looks for `Death star/Data` inside `C:\Users\<you>\Box` (Windows) or
`~/Library/CloudStorage/Box-Box` (Mac).

**Only if your data is somewhere else** (a different drive, a server, a copy
outside Box), make a `config/paths.yaml`:

1. In the repo's `config/` folder, copy `paths_template.yaml` and name the
   copy `paths.yaml`.
2. Open it in any text editor and set the three folders. Use forward slashes,
   even on Windows:
   ```yaml
   raw_dir:          "D:/projects/deathstar_data/Raw"
   intermediate_dir: "D:/projects/deathstar_data/Intermediate"
   clean_dir:        "D:/projects/deathstar_data/Clean"
   ```

About `paths.yaml`:
- It belongs to **you and this computer only**. Git ignores it, so it is
  never uploaded and never overwritten when you pull other people's code.
- You write it once. It stays in place when you switch branches or pull.
- You never refer to it in your code. Scripts use `paths$clean_dir` and the
  loader fills in the folder for whoever runs the script.
- If you clone the repo on a second computer, that computer needs its own
  (or Box Drive in the default place).

### 6. Check that it works

**R:** double-click `DeathStar.Rproj` in the repo folder to open RStudio,
then in the console run:

```r
install.packages("yaml")   # first time only
source("DeathStar/utils/project_paths.R"); check_paths()
```

**Python:** from the repo folder, run `pip install pyyaml` and then
`python DeathStar/utils/project_paths.py`.

`raw_dir`, `intermediate_dir`, `clean_dir` and `output_dir` should all say
`ok`, followed by a list of the files in your Clean folder.

### 7. Install packages

- R: `source("DeathStar/prism/packages.R")`
- Python: `pip install -r DeathStar/prism/requirements.txt`

### 8. Try the starter script

Run `DeathStar/analysis/_template.R` (or `_template.py`). It reads the CZ
panel from Box and writes `output/figures/template_example.png` and
`output/tables/template_example.tex`. If that works, everything is set up.
Template outputs are ignored by git, so you don't need to delete them.

---

## Writing code that runs for everyone

Rule: **a script must run unchanged on every teammate's computer.** So:

- **Never type a drive letter or personal folder** (`C:/Users/abc123/...`,
  `Z:/...`, `~/Desktop/...`), and never use `setwd()`.
- **Read data from** `paths$raw_dir`, `paths$intermediate_dir`, `paths$clean_dir`.
- **Write tables and figures to** `paths$output_dir` (the repo's `output/`).
- **Write datasets** to `paths$intermediate_dir` or `paths$clean_dir`, never
  into the repo.

### Starting a new script

Copy `DeathStar/analysis/_template.R` (or `_template.py`) into the right
folder (`build/`, `analysis/` or `figures/`), give it a descriptive name,
fill in the header block, and replace the example analysis. Every R script
starts like this, with RStudio opened through `DeathStar.Rproj`:

```r
source("DeathStar/utils/project_paths.R")   # sets up `paths` for this computer

library(arrow)
panel <- read_parquet(file.path(paths$clean_dir, "tx_cz_daily_panel.parquet"))
ggsave(file.path(paths$output_dir, "figures", "my_plot.png"), my_plot)
```

`paths$clean_dir` points to the Z: drive for one person and to Box Drive for
another, but the script is the same for both.

Python:

```python
import os, sys
from pathlib import Path
sys.path.insert(0, str(Path(os.path.abspath(__file__)).parents[1] / "utils"))
from project_paths import load_paths

paths = load_paths()
df = pd.read_parquet(Path(paths["clean_dir"]) / "tx_cz_daily_panel.parquet")
```

The pipeline scripts in `prism/` and `figures/` use a longer four-line header
that also works when run with `Rscript` from any folder. Either header is fine.

### Working in Stata

Stata is supported alongside R and Python (the RD analysis was first written
in Stata). It follows the same rules as R and Python: no typed paths.

1. **Install the packages once:** `do "DeathStar/utils/stata_packages.do"`
   (needs Stata 16+ with Python and `pyarrow` for `pq`, which reads the
   parquet files). SSC can't pin versions: the script prints the installed
   version of each package, so keep that in your log if you need to compare
   results across machines.
2. **Open Stata at your clone:** `cd "<your clone>"` as the first command
   (Stata has no equivalent of `DeathStar.Rproj` that sets this reliably).
   The path loader also works from any subfolder of the clone.
3. **Start from** `DeathStar/analysis/_template.do`. Its first lines are
   `do "DeathStar/utils/project_paths.do"`, which defines `$clean_dir`,
   `$intermediate_dir`, `$raw_dir`, `$output_dir` and `$logs`.
4. **Never type a path:** use `$clean_dir/...`, never `Z:/...` or
   `~/Box/...`. Check your setup with `do "DeathStar/utils/project_paths.do"`
   followed by `check_paths`.
5. **Outputs:** figures and tables go to `$output_dir/figures` and
   `$output_dir/tables` (the repo's `output/`, read by Overleaf); datasets go
   to `$intermediate_dir` or `$clean_dir`; logs go to `$logs` (outside the
   repo). `*.dta`, `*.smcl` and `*.gph` are gitignored.

---

## Day to day

### Code

You never edit `main` directly. Each task gets its own **branch**, which is
your private copy of the code. When the task is done, a **pull request** (PR)
asks to merge your branch into `main`, and a teammate looks it over first.

**1. Start: get the latest code.**
GitHub Desktop → *Current branch* → `main` → **Fetch origin**, then **Pull
origin** if it appears.

**2. Make a branch for your task.**
*Current branch* → **New branch** → a short name for the task
(`event-study-cz`, `fix-claims-dates`) → *Create branch*.

**3. Work as you normally would.**
Edit and run scripts in RStudio or your editor. GitHub Desktop lists every
file you changed.

**4. Commit: save a snapshot.**
Do this whenever you finish a meaningful piece, several times a day if you
like. In GitHub Desktop:
- Tick only the files that belong to this change. Untick stray files.
- Write a one-line summary of what changed and why, e.g. *"Add CZ event study
  with 95/100°F bins"*.
- Click **Commit to `<your-branch>`**.

If a script changed a table or figure in `output/`, **commit the new output
together with the script** so the paper always matches the code.

**5. Push: upload your branch.**
Click **Push origin** (the first time it says **Publish branch**). Your work
is now backed up on GitHub, but `main` hasn't changed yet.

**6. Open a pull request when the task is done.**
Click **Create Pull Request**. A browser opens; add a sentence or two on what
the change does and anything a reviewer should check, then **Create pull
request**. Ask a teammate to review.

**7. Review and merge.**
The reviewer reads the changes on GitHub (*Files changed* tab), ideally runs
the script, and leaves comments or approves. To change something, edit,
commit and push again on the same branch; the PR updates by itself. Once it's
approved, click **Merge pull request** → **Delete branch**.

**8. Back to `main`.**
In GitHub Desktop switch to `main` and **Pull**. Start the next task at step 2.

Keep branches short, a few days rather than weeks. The longer a branch lives,
the more likely someone else edits the same lines.

### Writing (Overleaf)

The Overleaf project is a copy of this repo. You sync it by hand, in both
directions:

1. **Before writing:** Overleaf **Menu → GitHub** (under *Integrations*) → **Pull GitHub
   changes into Overleaf**. This brings in the latest tables, figures and teammates' text.
2. **Write** in Overleaf as usual.
3. **When you stop:** **Menu → GitHub → Push Overleaf changes to GitHub**,
   with a short message such as *"Draft results section"*.

Rules for the paper:
- Edit `.tex` files **only in Overleaf**, never on your computer. That way
  the only two-way sync is Overleaf ↔ GitHub.
- Tables and figures come straight from `output/` by file name:
  `\includegraphics{claims_seasonal.png}`, `\input{heat_claims_summary}`.
  **Never upload a table or figure to Overleaf.** To change one, change its
  script and merge the PR, then *Pull* in Overleaf.
- Images that no script makes (photos, posters) go in `writing/figures_static/`.
- Only Overleaf pushes go straight to `main` without a pull request.

### Data

- **Finding data:** check [DATA.md](DATA.md), which lists every dataset in Box,
  where it came from and which script makes it.
- **Making data others need:** write it with a script to `paths$clean_dir` or
  `paths$intermediate_dir`. If you work in Box Drive, that is already the
  shared copy. Then add a line to the change log at the bottom of
  [DATA.md](DATA.md) in your pull request.
- **Never edit a data file by hand.** Change the script and re-run it.
- **Never put data in git or Overleaf.** Anything in `output/` must be
  aggregated, with no individual claims or small cells. The TDI claims data is
  covered by a data use agreement.
- **Overwriting a shared file:** keep the same file name and tell the team. Box
  keeps old versions (right-click → *Version history*) if something goes wrong.

---

## When something goes wrong

**"Could not find the project data"**
Box Drive isn't in its default place, or `Death star/Data` isn't in your Box.
Check that `C:\Users\<you>\Box\Death star\Data\Clean` exists. If your data is
elsewhere, create `config/paths.yaml` (setup step 5).

**"there is no package called …"**
Install it: `install.packages("name")` or `pip install name`. If a script
needs a package that isn't in `packages.R` or `requirements.txt`, add it there
in your PR.

**GitHub Desktop says there's a merge conflict.**
You and someone else changed the same lines. GitHub Desktop lists the
conflicted files; open each one and look for blocks like:
```
<<<<<<< HEAD
your version
=======
their version
>>>>>>> main
```
Edit the block to the version you want, delete the three marker lines, save,
then **Continue merge** / commit. If you're unsure, stop and ask. Nothing is
lost until you commit.

**A conflict in a `.png`, `.pdf` or table in `output/`.**
Git can't merge images. Pick either version, finish the merge, then **re-run
the script** that makes the file and commit the fresh output.

**I committed to `main` by mistake.**
Don't push. In GitHub Desktop: *Branch → New branch*. It offers to bring your
changes along, so your commit moves to the new branch. Then switch back to
`main`, *Branch → Reset to this commit* on the last commit that isn't yours,
and push the new branch and open a PR as usual. Ask if unsure.

**I committed a data file or something private.**
Don't push. If you already pushed, tell Emil right away. Removing a file from
git history takes extra steps, and the sooner it's done the better.

**Overleaf says it couldn't push, or made a new branch.**
Someone changed the same `.tex` lines on GitHub. Overleaf puts its version on
a new branch on GitHub; open a pull request from that branch to `main` and
resolve it there, or ask Emil.

**I want to throw away changes I haven't committed.**
GitHub Desktop → right-click the file → *Discard changes*.

---

## Rules

1. Code changes go through a branch and a pull request, never directly into `main`.
2. No hardcoded paths: data from `paths$...`, output to `paths$output_dir`.
3. Tables and figures only come from scripts, and are committed with them.
4. `.tex` files are only edited in Overleaf.
5. Data lives in Box, never in git or Overleaf, and is never edited by hand.

---

## For the project owner

- **Overleaf ↔ GitHub link.** The Overleaf project was created from this repo
  (Overleaf → *New project → Import from GitHub*), so Overleaf holds the whole
  repo. Main document: `writing/proposal_long_version.tex` (or whichever paper
  file is current: *Menu → Main document*). Overleaf syncs only the default
  branch and stops syncing if the repo's text files exceed 7 MB, so keep data
  and large CSVs out of git.
- **`main` is not technically protected.** Branch protection needs GitHub
  Pro (or a public repo), and it would also block Overleaf's direct pushes.
  "Code through pull requests" is a team rule, not something GitHub enforces.
- **Pushing data to Box** from the Z: drive: `DeathStar/utils/sync_to_box.ps1`
  (dry run by default; `-Run` to copy). Requires `box_dir` in `config/paths.yaml`.
