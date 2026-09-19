# Explicit setup only. Never called automatically during an interview.
source(file.path("R", "runtime.R"))
baseline <- read.dcf("BASELINE.dcf")
target <- baseline[1L, "R-Version"]
if (as.character(getRversion()) != target) stop(
  "This release requires R ", target, "; you are running ", getRversion(), ".\n",
  "Install/select R ", target, " and restart R/RStudio before continuing.\n",
  "Windows installer: https://cran.r-project.org/bin/windows/base/old/", target, "/",
  call. = FALSE)
lib <- realise_library()
dir.create(lib, recursive = TRUE, showWarnings = FALSE)
use_realise_library()
expected <- utils::read.csv("package-versions.csv", colClasses = "character")
renv_version <- expected$version[expected$package == "renv"]
if (length(renv_version) != 1L) stop("Baseline does not specify renv.")
confirm <- if (interactive()) {
  utils::menu(c("Restore the exact study packages in this project", "Cancel"),
               title = "REALISE setup — this will not update your other R projects") == 1L
} else "--yes" %in% commandArgs(trailingOnly = TRUE)
if (!confirm) stop("Setup cancelled. For a scripted install use Rscript install_packages.R --yes.", call. = FALSE)
options(timeout = max(300, getOption("timeout")), repos = c(CRAN = "https://cloud.r-project.org"))
installed <- utils::installed.packages(lib.loc = lib)
if (!"renv" %in% rownames(installed) || installed["renv", "Version"] != renv_version) {
  artifact <- tempfile(fileext = ".tar.gz")
  urls <- paste0("https://cloud.r-project.org/src/contrib/",
                  c("", "Archive/renv/"), "renv_", renv_version, ".tar.gz")
  downloaded <- FALSE
  for (url in urls) {
    status <- tryCatch(utils::download.file(url, artifact, mode = "wb", quiet = TRUE), error = function(e) 1L)
    if (identical(status, 0L)) { downloaded <- TRUE; break }
  }
  if (!downloaded) stop("Could not download the pinned renv release. Check internet access; do not change the lockfile.")
  utils::install.packages(artifact, repos = NULL, type = "source", lib = lib)
  unlink(artifact)
}
renv::restore(project = getwd(), library = lib, lockfile = "renv.lock",
              prompt = FALSE, clean = FALSE, transactional = TRUE, retry = FALSE)
require_study_runtime()
message("Study baseline restored. Now run source('validate_project.R') and source('run_app.R').")
