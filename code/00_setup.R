# 00_setup.R -- paths and helpers, sourced by every script. Run the scripts from the package root.
suppressPackageStartupMessages(library(data.table))
options(width = 170, warn = 1)
setDTthreads(4)
if (!file.exists("code/00_setup.R")) stop("Run the scripts from the package root (the folder that holds code/).")
ROOT <- normalizePath(".", winslash = "/")
CLEAN <- file.path(ROOT, "data/clean"); SPAT <- file.path(ROOT, "data/spatial")          # cleaned data and map layers (read only)
FIT <- file.path(ROOT, "output/fits")                                                    # fitted model used by later scripts
EST <- file.path(ROOT, "output/estimates"); TAB <- file.path(ROOT, "output/tables"); FIG <- file.path(ROOT, "output/figures")
for (d in c(FIT, EST, file.path(TAB, "latex"), FIG)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
# missing counted as zero
na0 <- function(x) fifelse(is.na(x), 0, as.numeric(x))
# significance stars for tables
stars <- function(p) fcase(p < .01, "***", p < .05, "**", p < .1, "*", default = "")
# weighted quantile (median by default)
wq <- function(x, w, p = .5) {
  k <- !is.na(x) & !is.na(w)
  x <- x[k]
  w <- w[k]
  i <- order(x)
  x[i][which(cumsum(w[i]) >= p * sum(w))[1]]
}
