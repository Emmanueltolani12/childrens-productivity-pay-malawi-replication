# 12_sensitivity.R -- How the ratio of child to adult days, the value of a child's day and the amount that replaces
#   children's farm work change when an assumption of the estimate does not hold.
# Input:  farms.rds, plots_est.rds, persons.rds
# Output: sensitivity.csv (Table 8), strength.csv (strength of the instruments
#         and sets valid with weak instruments), roster.csv (Table A1)

# ------------------------------------------------------------------------------
# 1. Data and an estimator with a free labour index
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
Z <- readRDS(file.path(CLEAN, "farms.rds"))
P <- readRDS(file.path(CLEAN, "persons.rds"))
Y <- readRDS(file.path(CLEAN, "plots_est.rds"))
Z[, hkids := na0(hkids)]
# Schooling and illness of adults, share of the area with good soil (-1: not known)
pp <- P[age >= 18, .(admean = mean(grade, na.rm = TRUE), adill = mean(ill == 1, na.rm = TRUE)), by = .(s, hid)]
so <- Y[soilq %in% 1:3, .(soilgood = sum(ha * (soilq == 1)) / sum(ha)), by = .(s, hid)]
Z <- merge(merge(Z, pp, by = c("s", "hid"), all.x = TRUE), so, by = c("s", "hid"), all.x = TRUE)
for (v in c("admean", "adill", "soilgood")) {
  set(Z, j = paste0(v, "0"), value = fifelse(is.finite(Z[[v]]), Z[[v]], -1))
  set(Z, j = paste0("no", v), value = as.integer(!is.finite(Z[[v]])))
}
# Farms, labour index -> result of theta_core(). lab(d, t) is the log of effective labour at theta = t,
# out the outcome, w the weights of the observations.
est <- function(lab, ctrl = CTRL, out = Z$ly, w = rep(1, nrow(Z)), grid = seq(0, 2.5, .05)) {
  d <- copy(Z)
  set(d, j = "ly", value = out)
  set(d, j = "ww", value = w)
  v <- unique(c(all.vars(as.formula(paste("~", ctrl))), IV0, "dkid", "dad", "hired", "ly", "eas", "ea", "ww"))
  d <- d[complete.cases(d[, ..v])]
  for (q in 1:3) {
    d <- d[, if (.N > 1) .SD, by = eas]
  }
  X <- model.matrix(as.formula(paste("~", ctrl)), d)[, -1]
  Lg <- sapply(grid, function(t) lab(d, t))
  l <- as.list(d)
  M <- fixest::demean(cbind(l$ly, do.call(cbind, l[IV0]), Lg, X), as.data.frame(l["eas"]), weights = l$ww, nthreads = 2)
  ni <- length(IV0)
  p <- 1 + ni + length(grid)
  R <- qr.resid(qr(M[, -(1:p)] * sqrt(l$ww)), M[, 1:p] * sqrt(l$ww))
  theta_core(R[, 1], R[, 2:(1 + ni)], R[, (2 + ni):p], as.integer(factor(l$ea)), grid)
}
# Labour index with perfect substitution
L0 <- function(d, t) log(pmax(d$dad + d$hired + t * d$dkid, .5))

# ------------------------------------------------------------------------------
# 2. Value of a day and need under each assumption
# ------------------------------------------------------------------------------
# Farms on which children work; output is capped at total consumption as in 11_compensation.R, unless cap = FALSE
K <- Z[dkid > 0 & !is.na(cons24)]
R <- list()
# Label, estimate, share of output lost and value of a day as functions of beta and theta -> one row
add <- function(lab, r, loss = NULL, val = NULL, cap = TRUE) {
  A <- K$dad + K$hired
  y <- if (cap) pmin(K$yr, K$cons24) else K$yr
  if (is.null(loss)) loss <- function(b, t) 1 - (A / (A + t * K$dkid))^b
  if (is.null(val)) val <- function(b, t) b * t * K$yr / (A + t * K$dkid)
  nd <- function(b, t) weighted.mean(y * loss(b, t), K$wgt)
  # families with a child aged 10-17 whose need is at most MWK 25,000 for each of them, percent
  nk <- K$b1 + K$g1 + K$b2 + K$g2
  cv <- function(b, t) 100 * weighted.mean((y * loss(b, t) <= 25000 * nk)[nk > 0], K$wgt[nk > 0])
  q <- if (is.null(r$reg)) c(NA, NA) else range(over(r$reg, nd))
  R[[length(R) + 1]] <<- data.table(
    spec = lab, theta = r$theta, lo = r$lo, hi = r$hi, beta = r$beta, J = r$J, p = r$p,
    value = wq(val(r$beta, r$theta), K$wgt), need = nd(r$beta, r$theta), need_lo = q[1], need_hi = q[2],
    cover = cv(r$beta, r$theta)
  )
}
b0 <- est(L0)
add("baseline", b0)
# a child, or any member, changes output by a fixed percentage without working more
kids <- Z[, b1 + g1 + b2 + g2]
for (x in c(-.01, -.005, .005, .01)) {
  add(paste("child", 100 * x), est(L0, out = Z$ly - x * kids))
}
for (x in c(-.01, .01)) {
  add(paste("member", 100 * x), est(L0, out = Z$ly - x * (kids + Z$am + Z$af)))
}
# children and adults are imperfect substitutes (CES index with elasticity e)
for (e in c(5, 2)) {
  r0 <- (e - 1) / e
  r <- est(function(d, t) log(pmax((d$dad + d$hired)^r0 + t * d$dkid^r0, .5^r0)) / r0, grid = seq(0, 6, .1))
  A <- K$dad + K$hired
  ix <- function(t) (A^r0 + t * K$dkid^r0)^(1 / r0)
  add(
    paste("elasticity", e), r,
    loss = function(b, t) 1 - (A / ix(t))^b,
    val = function(b, t) b * K$yr * t * K$dkid^(r0 - 1) / ix(t)^r0
  )
}
# adults of the family replace part of the children's work
for (q in c(.25, .5)) {
  A <- K$dad + K$hired
  add(paste("adults replace", 100 * q), b0, loss = function(b, t) 1 - ((A + q * t * K$dkid) / (A + t * K$dkid))^b)
}
# fertiliser held constant
CF <- paste(CTRL, "+ lf + nof")
add("fertiliser held constant", est(L0, CF))
# soil, illness and schooling of adults as further controls
add("soil, illness and schooling", est(L0, paste(CTRL, "+ admean0 + noadmean + adill0 + noadill + soilgood0 + nosoilgood")))
# hired children counted at theta, survey weights, output not capped at consumption
add("hired children", est(function(d, t) log(pmax(d$dad + d$hired - (1 - t) * d$hkids + t * d$dkid, .5))))
add("survey weights", est(L0, w = Z$wgt / ave(Z$wgt, Z$s)))
add("no cap", b0, cap = FALSE)
R <- rbindlist(R)
fwrite(R, file.path(EST, "sensitivity.csv"))
print(R, digits = 3)

# ------------------------------------------------------------------------------
# 3. Strength of the instruments
# ------------------------------------------------------------------------------
Fs <- sapply(c("dkid", "dad"), function(v) {
  m <- feols(as.formula(paste(v, "~", paste(IV0, collapse = "+"), "+", CTRL, "| eas")), Z, cluster = ~ea)
  wald(m, paste0("^", IV0, "$"), print = FALSE)$stat
})
g <- b0$prof
S <- data.table(
  f_child = Fs[1], f_adult = Fs[2], sw_lo = b0$swlo, sw_hi = b0$swhi,
  # values of theta in the joint set of theta and beta with six moments
  joint_lo = g[J < qchisq(.95, 6), min(grid)], joint_hi = g[J < qchisq(.95, 6), max(grid)]
)
fwrite(S, file.path(EST, "strength.csv"))
print(S)

# ------------------------------------------------------------------------------
# 4. Household members and characteristics of farm and family
# ------------------------------------------------------------------------------
# Difference with one more member of each age, same enumeration area and round
Z[, `:=`(k59 = b59 + g59, k1013 = b1 + g1, k1417 = b2 + g2, a1864 = am + af, adillp = 100 * adill, soilp = 100 * soilgood)]
m1 <- c("k59", "k1013", "k1417", "a1864")
HH <- "hfem + hage + I(hage^2) + k4 + ol"
O <- rbindlist(lapply(c("hgrade", "admean", "lha", "soilp", "adillp", "lf"), function(v) {
  x <- if (v %in% c("hgrade", "admean")) "" else "+ hg"
  if (!v %in% c("lha")) x <- paste(x, "+ lha + I(lha^2)")
  m <- feols(as.formula(paste(v, "~", paste(m1, collapse = "+"), "+", HH, x, "| eas")), Z, cluster = ~ea)
  data.table(outcome = v, member = m1, b = coef(m)[m1], se = se(m)[m1], mean = mean(Z[[v]], na.rm = TRUE), n = nobs(m))
}))
fwrite(O, file.path(EST, "roster.csv"))
print(O, digits = 2)
