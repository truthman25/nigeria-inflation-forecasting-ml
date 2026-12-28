# ==============================================================================
# scripts/generate_renv_lock.R
# Generates a clean, reproducible renv.lock lockfile pinned strictly to the
# declared package dependencies in DESCRIPTION (type = "explicit").
# ==============================================================================

if (!requireNamespace("renv", quietly = TRUE)) {
  stop("Package 'renv' must be installed to generate renv.lock.")
}

renv::snapshot(
  project = ".",
  lockfile = "renv.lock",
  type = "explicit",
  prompt = FALSE
)

cat("renv.lock generated cleanly from DESCRIPTION.\n")
