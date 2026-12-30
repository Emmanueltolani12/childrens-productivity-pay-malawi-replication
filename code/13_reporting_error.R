# 13_reporting_error.R -- What the estimator returns when reported days differ from days worked. Output is built from
#   days taken as true with a known ratio of child to adult days, errors are added to the reports, and the ratio is
#   estimated again.
# Input:  farms.rds
# Output: reporting.csv (Table A2, one row per kind of error)

# ------------------------------------------------------------------------------
# 1. Farms, true days and output
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
suppressMessages(library(parallel))
TH <- .75
BE <- .28
DRAWS <- 200
D <- readRDS(file.path(CLEAN, "farms.rds"))[, .(s, ea, eas, wgt, yr, ly, dkid, dad, hired, lha, hfem, hage, hg, k4, ol, b1, g1, b2, g2, am, af)]
D <- D[complete.cases(D)]
for (q in 1:3) {
  D <- D[, if (.N > 1) .SD, by = eas]
}
D[, `:=`(tk = dkid, ta = dad)]
D[, tl := log(pmax(ta + hired + TH * tk, .5))]
# output apart from labour: fitted part and residual, whose sign is drawn for each enumeration area
m <- feols(as.formula(paste("I(ly - BE * tl) ~", CTRL, "| eas")), D)
D[, `:=`(fit = fitted(m), res = resid(m))]

# ------------------------------------------------------------------------------
# 2. One draw: errors in the reports, estimates and the total need
# ------------------------------------------------------------------------------
draw <- function(i, kind) {
  set.seed(5000 + i)
  d <- copy(D)
  d[, sg := sample(c(-1, 1), 1), by = ea]
  d[, ly := fit + BE * tl + res * sg]
  n <- nrow(d)
  if (kind == "proportional") {
    d[, `:=`(dkid = tk * exp(rnorm(n, -.7^2 / 2, .7)), dad = ta * exp(rnorm(n, -.4^2 / 2, .4)))]
  } else if (kind == "additive") {
    d[, dkid := pmax(0, tk + rnorm(n, 0, 15))]
  } else if (kind == "half") {
    d[, dkid := .5 * tk]
  } else if (kind == "omitted") {
    d[runif(n) < .4, dkid := 0]
  }
  r <- theta_iv(d, IV0, grid = seq(0, 2.6, .1))
  q <- theta_nls(d, c("dad", "hired"), "dkid", CTRL, "eas", start = .5)
  # sum of needs with reported days against the sum with true days
  tr <- D[tk > 0, sum(wgt * yr * (1 - ((ta + hired) / (ta + hired + TH * tk))^BE))]
  nd <- d[dkid > 0, sum(wgt * yr * (1 - ((dad + hired) / (dad + hired + r$theta * dkid))^r$beta))]
  c(gmm = r$theta, beta = r$beta, nls = unname(q$theta), need = 100 * nd / tr, cover = as.numeric(r$lo <= TH & r$hi >= TH))
}

# ------------------------------------------------------------------------------
# 3. All draws
# ------------------------------------------------------------------------------
kinds <- c("none", "proportional", "additive", "half", "omitted")
J <- CJ(kind = kinds, i = seq_len(DRAWS), sorted = FALSE)
cl <- makeCluster(6)
invisible(clusterEvalQ(cl, {
  suppressWarnings(source("code/00_setup.R"))
  source("code/00_functions_theta.R")
  setDTthreads(1)
  setFixest_nthreads(1)
}))
clusterExport(cl, c("D", "TH", "BE", "J", "draw"))
o <- parSapply(cl, seq_len(nrow(J)), function(k) draw(J$i[k], J$kind[k]), chunk.size = 5)
stopCluster(cl)
o <- cbind(J, as.data.table(t(o)))
S <- o[, .(
  draws = .N, theta = median(gmm), theta_mean = mean(gmm), q10 = quantile(gmm, .1), q90 = quantile(gmm, .9),
  nls = median(nls), beta = median(beta), need = median(need), cover = 100 * mean(cover)
), by = kind]
fwrite(S, file.path(EST, "reporting.csv"))
print(S, digits = 3)
