# tools/sync_from_project.R
# Copies the authors' scripts from their project folder, where every script
# sits in one flat folder, into this repository, where R/ groups them by role.
#
#   Rscript tools/sync_from_project.R C:/Users/tur277/TG
#
# Run it from the repository root. For each script in R/ (in any subfolder),
# it copies the project folder's version over it when the two differ, and
# reports what it copied. It never deletes a file and never adds one: it lists
# the scripts in the project folder that R/ does not have, so you can decide
# where each belongs, and the scripts in R/ that the project folder lacks.
# Review the result with `git diff` before you commit.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1 || !dir.exists(args[1]))
  stop("Name the project folder: Rscript tools/sync_from_project.R <folder>", call. = FALSE)
if (!dir.exists("R/shared"))
  stop("Run this from the repository root.", call. = FALSE)
project <- normalizePath(args[1], winslash = "/")

repo <- list.files("R", pattern = "\\.[Rr]$", recursive = TRUE, full.names = TRUE)
names(repo) <- basename(repo)
if (anyDuplicated(names(repo)))
  stop("Two scripts under R/ share a name: ",
       paste(unique(names(repo)[duplicated(names(repo))]), collapse = ", "), call. = FALSE)
theirs <- list.files(project, pattern = "\\.[Rr]$")

copied <- character(0)
for (f in intersect(names(repo), theirs)) {
  from <- file.path(project, f)
  if (unname(tools::md5sum(from)) != unname(tools::md5sum(repo[[f]]))) {
    if (!file.copy(from, repo[[f]], overwrite = TRUE)) stop("Could not copy ", f, call. = FALSE)
    copied <- c(copied, repo[[f]])
  }
}
cat(sprintf("Copied %d changed script(s) from %s:\n", length(copied), project))
if (length(copied)) cat(paste0("  ", copied, "\n"), sep = "")
extra <- setdiff(theirs, names(repo))
if (length(extra)) {
  cat("\nIn the project folder but not in R/ (copy any that belong into the right subfolder):\n")
  cat(paste0("  ", extra, "\n"), sep = "")
}
missing <- setdiff(names(repo), theirs)
if (length(missing)) {
  cat("\nIn R/ but not in the project folder (left as they are):\n")
  cat(paste0("  ", repo[missing], "\n"), sep = "")
}
cat("\nReview the changes with `git diff` before you commit.\n")
