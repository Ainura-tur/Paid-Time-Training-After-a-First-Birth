# =============================================================================
# PACKAGES.R
#
# Installs the packages that the code uses and compares their versions with the
# reference versions below. run_all.R sources it first, so a full run needs no
# separate call.
#
# fixest 0.14.2 is the version of the paper's reference run (R 4.5.2, Windows 11).
# Newer versions usually work; a mismatch prints a note and does not stop the run.
# SKIP_PACKAGE_INSTALL=1 checks without installing.
# =============================================================================

# Namespace protection (avoid MASS/stats masking dplyr verbs)
# PACKAGES.R attaches nothing, so the aliases are set only once dplyr is
# installed; the block below runs at the foot of this file.

cran_pkgs <- c(
  tidyverse    = "2.0.0",   # dplyr, tidyr and ggplot2 in the stages; more in the loader
  fixest       = "0.14.2",  # fixed effects, sunab() event studies
  patchwork    = "1.3.2",   # figure composition
  HonestDiD    = "0.2.8",   # Rambachan-Roth bounds on training and wages
  haven        = "2.5.5",   # read_dta() for the raw release (loader, Wave 24 check)
  digest       = "0.6.37"   # fingerprints of the panel (loader) and of the two-date checkpoints
)

repos <- getOption("repos")
if (is.null(repos) || identical(unname(repos["CRAN"]), "@CRAN@"))
  repos <- c(CRAN = "https://cloud.r-project.org")

if (!identical(Sys.getenv("SKIP_PACKAGE_INSTALL"), "1")) {
  for (pkg in names(cran_pkgs)) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      message(sprintf("Installing '%s' ...", pkg))
      tryCatch(utils::install.packages(pkg, repos = repos),
               error = function(e) message("  could not install ", pkg, ": ",
                                           conditionMessage(e)))
    }
  }
}

cat("\nDependency check (reference run: R 4.5.2):\n")
cat(sprintf("  R: installed %s\n", getRversion()))
.missing_pkgs <- character(0)
for (pkg in names(cran_pkgs)) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    cat(sprintf("  %-13s MISSING\n", pkg)); .missing_pkgs <- c(.missing_pkgs, pkg); next
  }
  # package_version() reads "0.9-40" and "0.9.40" as the same version.
  have <- utils::packageVersion(pkg)
  want <- package_version(cran_pkgs[[pkg]])
  cat(sprintf("  %-13s %-10s %s\n", pkg, as.character(have),
              if (have == want) "ok" else if (have > want)
                sprintf("newer than reference %s", as.character(want)) else
                  sprintf("OLDER than reference %s", as.character(want))))
}
if (length(.missing_pkgs))
  cat("\n  Missing: ", paste(.missing_pkgs, collapse = ", "),
      ". The generator and the checks need only dplyr and fixest;\n",
      "  the stages that use a missing package will stop and name it.\n", sep = "")

if (requireNamespace("dplyr", quietly = TRUE)) {
  # Namespace protection (avoid MASS/stats masking dplyr verbs)
  select    <- dplyr::select;    filter    <- dplyr::filter
  mutate    <- dplyr::mutate;    slice     <- dplyr::slice
  recode    <- dplyr::recode;    rename    <- dplyr::rename
  summarise <- dplyr::summarise; summarize <- dplyr::summarize
  arrange   <- dplyr::arrange;   count     <- dplyr::count
  lag       <- dplyr::lag
}
cat("\nPACKAGES.R complete.\n")
