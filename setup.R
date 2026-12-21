#!/usr/bin/env Rscript
# To install to a non-default library location, set the environment variable
# R_LIBS_USER.

deps_only <- as.logical(Sys.getenv("DEPS_ONLY"))
if (is.na(deps_only)) {
  deps_only <- FALSE
}

print(paste("Only install dependencies =", deps_only))

# Keep configured HTTPS mirrors, including binary repositories in Docker.
repos <- getOption("repos")
if (!isTRUE(startsWith(repos["CRAN"], "https://"))) {
  repos["CRAN"] <- "https://cloud.r-project.org"
}
options(repos = repos)

missing_packages <- function(packages) {
  packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
}

# Installers can report failures as warnings and still return successfully.
check_packages <- function(packages) {
  missing <- missing_packages(packages)
  if (length(missing)) {
    stop("Could not load required packages: ", paste(missing, collapse = ", "))
  }
}

bootstrap <- c("remotes", "devtools", "BiocManager")
missing <- missing_packages(bootstrap)
if (length(missing)) {
  install.packages(missing)
  check_packages(missing)
}

# Install Bioconductor packages separately because devtools may fail to resolve them.
bioc <- c("flowCore", "flowDensity")
BiocManager::install(bioc, update = FALSE, ask = FALSE)
check_packages(bioc)

install <- if (deps_only) devtools::install_deps else devtools::install
install(dependencies = TRUE, upgrade = FALSE)

fields <- c("Depends", "Imports", "LinkingTo", "Suggests")
description <- read.dcf("DESCRIPTION", fields = c("Package", fields))
package <- description[1, "Package"]
dependencies <- tools::package_dependencies(package, db = description, which = fields)
check_packages(dependencies[[package]])
if (!deps_only) {
  check_packages(package)
}
