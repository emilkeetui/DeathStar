# ============================================================
# Script: project_paths.R
# Purpose: Load this person's data locations from config/paths.yaml so the
#          same code runs on the Z: drive, Box Drive, or anywhere else.
# Inputs:  config/paths.yaml (optional, gitignored; copy from
#            config/paths_template.yaml) — without it, data is read from
#            Box Drive's default location, <home>/Box/Death star/Data
#          DeathStar/prism/config.yaml (pipeline config with {placeholders})
# Outputs: `repo_root`, `paths` (named list), load_config(), check_paths()
# Author: EK  Date: 2026-10-06
# ============================================================
#
# Usage: open DeathStar.Rproj (so the working directory is the repo root) and
# put this line at the top of any R script, BEFORE any library() calls (this
# file also sets the optional r_lib package library):
#
#   source("DeathStar/utils/project_paths.R")
#
# Scripts run with Rscript from another folder use the longer form instead,
# which searches upward for the repo root:
#
#   .root <- normalizePath(getwd(), "/")
#   while (!file.exists(file.path(.root, "config/paths_template.yaml")) &&
#          dirname(.root) != .root) .root <- dirname(.root)
#   source(file.path(.root, "DeathStar/utils/project_paths.R"))
#
# Then read data with e.g. file.path(paths$clean_dir, "tx_cz_daily_weather.parquet")
# and write output with e.g. file.path(paths$output_dir, "figures", "x.png").
#
# To check your setup:  source("DeathStar/utils/project_paths.R"); check_paths()

repo_root <- local({
  root <- normalizePath(getwd(), "/")
  while (!file.exists(file.path(root, "config/paths_template.yaml")) &&
         dirname(root) != root) root <- dirname(root)
  if (!file.exists(file.path(root, "config/paths_template.yaml"))) {
    stop("Could not find the repo root. Set your working directory to the ",
         "DeathStar repo (or open it as an RStudio project).")
  }
  root
})

# Box Drive's default install location on this machine, or NULL if absent.
# Windows: C:/Users/<you>/Box.  Mac: ~/Library/CloudStorage/Box-Box.
find_box_data <- function() {
  homes <- unique(c(Sys.getenv("USERPROFILE"), Sys.getenv("HOME"), path.expand("~")))
  homes <- homes[nzchar(homes)]
  candidates <- c(file.path(homes, "Box"), file.path(homes, "Library/CloudStorage/Box-Box"))
  candidates <- file.path(candidates, "Death star/Data")
  hit <- candidates[dir.exists(candidates)]
  if (length(hit)) normalizePath(hit[1], "/") else NULL
}

paths_file <- file.path(repo_root, "config/paths.yaml")

local({
  if (!file.exists(paths_file)) return(invisible())
  # r_lib has to be applied before library(yaml), so read it with a regex.
  lines <- readLines(paths_file, warn = FALSE)
  r_lib <- regmatches(lines, regexec('^r_lib:\\s*"?([^"#]*?)"?\\s*(#.*)?$', lines))
  r_lib <- unlist(lapply(r_lib, `[`, 2))
  r_lib <- r_lib[!is.na(r_lib) & nzchar(r_lib)]
  if (length(r_lib) && dir.exists(r_lib[1])) .libPaths(c(r_lib[1], .libPaths()))
})

# config/paths.yaml wins; any required folder it doesn't set comes from the
# Box Drive default, so most people need no paths.yaml at all.
paths <- local({
  p <- if (file.exists(paths_file)) yaml::read_yaml(paths_file) else list()
  p <- p[!vapply(p, is.null, logical(1))]
  box <- find_box_data()
  if (!is.null(box)) {
    defaults <- list(raw_dir          = file.path(box, "Raw"),
                     intermediate_dir = file.path(box, "Intermediate"),
                     clean_dir        = file.path(box, "Clean"))
    for (k in names(defaults)) if (is.null(p[[k]])) p[[k]] <- defaults[[k]]
  }
  missing <- setdiff(c("raw_dir", "intermediate_dir", "clean_dir"), names(p))
  if (length(missing)) {
    stop("Could not find the project data. Either install Box Drive (so that ",
         "'Box/Death star/Data' exists in your home folder), or copy ",
         "config/paths_template.yaml to config/paths.yaml and set: ",
         paste(missing, collapse = ", "))
  }
  # Forward slashes only: values are pasted into double-quoted YAML strings
  # in config.yaml, where a backslash would start an escape sequence.
  p <- lapply(p, function(v) sub("/+$", "", gsub("\\\\", "/", v)))
  p$repo_dir   <- repo_root
  p$output_dir <- file.path(repo_root, "output")
  p
})

# Read a YAML config, replacing {raw_dir}, {clean_dir}, etc. with this
# person's paths. Other braces in the file (e.g. {year}) are left alone.
load_config <- function(config_path = file.path(repo_root, "DeathStar/prism/config.yaml")) {
  text <- readLines(config_path, warn = FALSE, encoding = "UTF-8")
  for (key in names(paths)) {
    text <- gsub(paste0("{", key, "}"), paths[[key]], text, fixed = TRUE)
  }
  yaml::yaml.load(paste(text, collapse = "\n"))
}

check_paths <- function() {
  cat("Repo root:", repo_root, "\n")
  cat("Paths from:", if (file.exists(paths_file)) "config/paths.yaml" else
      "Box Drive default (no config/paths.yaml)", "\n\n")
  keys <- c("raw_dir", "intermediate_dir", "clean_dir",
            "prism_raw_dir", "prism800_dir", "r_lib", "output_dir")
  for (k in keys) {
    if (is.null(paths[[k]])) {
      cat(sprintf("  [ -- ]     %-17s (not set)\n", k))
    } else {
      cat(sprintf("  [%s]  %-17s %s\n",
                  if (dir.exists(paths[[k]])) " ok  " else "MISSING", k, paths[[k]]))
    }
  }
  if (dir.exists(paths$clean_dir)) {
    files <- list.files(paths$clean_dir)
    files <- files[!dir.exists(file.path(paths$clean_dir, files))]
    cat("\n", length(files), " files in clean_dir:\n", sep = "")
    cat(paste0("    ", files, "\n"), sep = "")
  }
  invisible(paths)
}
