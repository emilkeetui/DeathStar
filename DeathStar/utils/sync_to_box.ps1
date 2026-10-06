# ============================================================
# Script: sync_to_box.ps1
# Purpose: Copy local data and output to the shared Box folder
# Inputs:  config/paths.yaml (raw_dir, intermediate_dir, clean_dir, box_dir)
#          output/, DATA.md
# Outputs: <box_dir>/Data/{Raw,Intermediate,Clean}, <box_dir>/Output,
#          <box_dir>/Data/DATA.md
# Author: EK  Date: 2026-10-06
# ============================================================
#
# One-way and additive: copies files that are new or newer locally, never
# deletes anything in Box (no /MIR or /PURGE), so teammates' files are safe.
#
# DRY RUN BY DEFAULT -- lists what would be copied. Add -Run to copy.
#
#   .\DeathStar\utils\sync_to_box.ps1                     # dry run: clean + output
#   .\DeathStar\utils\sync_to_box.ps1 -Run                # copy clean + output
#   .\DeathStar\utils\sync_to_box.ps1 -Run -Targets raw   # copy raw data
#   .\DeathStar\utils\sync_to_box.ps1 -Run -IncludeCsv    # also big CSV twins
#
# Targets: clean, output, intermediate, raw (any combination).

param(
    [ValidateSet("clean", "output", "intermediate", "raw")]
    [string[]]$Targets = @("clean", "output"),
    [switch]$Run,
    [switch]$IncludeCsv
)

$repoRoot  = (Resolve-Path (Join-Path $PSScriptRoot "..\..")).Path
$pathsFile = Join-Path $repoRoot "config\paths.yaml"
if (-not (Test-Path $pathsFile)) {
    throw "config/paths.yaml not found. Copy config/paths_template.yaml and fill it in."
}

# Minimal reader for flat `key: "value"` lines -- enough for paths.yaml.
$paths = @{}
foreach ($line in Get-Content $pathsFile) {
    if ($line -match '^\s*([A-Za-z_]+)\s*:\s*"?([^"#]*?)"?\s*(#.*)?$') {
        $paths[$Matches[1]] = $Matches[2].Trim()
    }
}
if (-not $paths["box_dir"]) {
    throw "Set box_dir in config/paths.yaml to your Box Drive 'Death star' folder."
}
$box = $paths["box_dir"]
if (-not (Test-Path $box)) { throw "box_dir not found: $box (is Box Drive running?)" }

$plan = @{
    clean        = @($paths["clean_dir"],        (Join-Path $box "Data\Clean"))
    intermediate = @($paths["intermediate_dir"], (Join-Path $box "Data\Intermediate"))
    raw          = @($paths["raw_dir"],          (Join-Path $box "Data\Raw"))
    output       = @((Join-Path $repoRoot "output"), (Join-Path $box "Output"))
}

# /E subfolders, /XO skip files that are older than Box's copy,
# /XD skip local backup folders, /R:2 /W:5 short retries on locked files.
$common = @("/E", "/XO", "/XD", "_backup_*", "__pycache__", "/R:2", "/W:5", "/NP")
if (-not $Run) {
    $common += "/L"
    Write-Host "DRY RUN -- nothing will be copied. Re-run with -Run to copy.`n" -ForegroundColor Yellow
}

foreach ($t in $Targets) {
    $src, $dst = $plan[$t]
    $extra = @()
    if (-not $IncludeCsv -and $t -ne "output") {
        # Skip CSVs that have a parquet twin (e.g. the 3 GB ZCTA weather CSV).
        $twins = Get-ChildItem -Path $src -Recurse -Filter *.csv -ErrorAction SilentlyContinue |
            Where-Object { Test-Path ([IO.Path]::ChangeExtension($_.FullName, ".parquet")) } |
            ForEach-Object { $_.Name }
        if ($twins) { $extra = @("/XF") + $twins }
    }
    Write-Host "== $t : $src  ->  $dst" -ForegroundColor Cyan
    robocopy $src $dst $common $extra
    if ($LASTEXITCODE -ge 8) { throw "robocopy failed for $t (exit code $LASTEXITCODE)" }
}

$dataMd = Join-Path $repoRoot "DATA.md"
if ($Run -and (Test-Path $dataMd)) {
    Copy-Item $dataMd (Join-Path $box "Data\DATA.md") -Force
    Write-Host "Copied DATA.md to Box Data/." -ForegroundColor Cyan
}
