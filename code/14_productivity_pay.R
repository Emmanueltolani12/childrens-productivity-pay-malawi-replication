# 14_productivity_pay.R -- Compares what children produce relative to adults on the family farm with what they are
#   paid relative to adults for casual work, by day and by hour, and asks whether the data show how well adults
#   replace children.
# Input:  farms.rds, plots_est.rds, labour.rds, persons.rds, households.rds
# Output: productivity_pay.csv (Table 5, Figure 2), casual_hours.csv (hours of a casual day),
#         hour_limits.csv (pay by hour without limits on hours), productivity_pay_versions.csv (Table 5),
#         substitution.csv (objective by elasticity of substitution)

# ------------------------------------------------------------------------------
# 1. Setup and data
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
setFixest_nthreads(2)
Z <- readRDS(file.path(CLEAN, "farms.rds"))
H <- readRDS(file.path(CLEAN, "households.rds"))
P <- readRDS(file.path(CLEAN, "persons.rds"))
# Days of men and women, and hours by age in units of six hours, on the plots whose harvest is counted
Y <- readRDS(file.path(CLEAN, "plots_est.rds"))
W <- merge(readRDS(file.path(CLEAN, "labour.rds")), Y[, .(s, hid, plot)], by = c("s", "hid", "plot"))[,
  .(h1 = sum(hrs[age <= 13]) / 6, h2 = sum(hrs[age %between% c(14, 17)]) / 6, ha_ = sum(hrs[age >= 18]) / 6),
  by = .(s, hid)
]
Y <- Y[, .(dm = sum(dm), df = sum(df)), by = .(s, hid)]
Z <- merge(merge(Z, Y, by = c("s", "hid")), W, by = c("s", "hid"), all.x = TRUE)
AM <- P[age >= 18 & !is.na(grade), .(admean = mean(grade)), by = .(s, hid)]
Z <- merge(Z, AM, by = c("s", "hid"), all.x = TRUE)[is.na(admean), admean := -1]

# ------------------------------------------------------------------------------
# 2. Pay for casual work: children relative to adults, women relative to men
# ------------------------------------------------------------------------------
d <- merge(
  P[y_gan == 1 & g_pay > 0 & age %between% c(10, 64), .(s, hid, age, female, g_pay, g_day, h_gan)],
  H[dupl == 0 & rural == 1, .(s, hid, ea, eas, year, wgt)],
  by = c("s", "hid")
)
d[, r := log(g_pay) - median(log(g_pay)), by = s]
d <- d[abs(r) <= log(20) + 1e-9] # pay more than 20 times above or below the median of the round is missing
d[, g := factor(fcase(age <= 13, "k1", age <= 17, "k2", default = "adult"), c("adult", "k1", "k2"))]
# Length of a casual day: hours of the last seven days over the usual days per week
d[, hd := fifelse(h_gan > 0 & g_day > 0, h_gan / g_day, NA_real_)]
d[, lw := log(g_pay)]
d[, lh := lw - log(pmin(pmax(hd, 1), 16))]
hs <- "eas^hid"
# Log pay regression -> ratio, standard error of its logarithm, 95% interval
pay <- function(y, x, fe, k, nm) {
  m <- feols(as.formula(paste(y, "~", x, "|", fe)), d, cluster = ~ea)
  b <- coef(m)[k]
  s <- se(m)[k]
  data.table(group = nm, ratio = exp(b), rlo = exp(b - 1.96 * s), rhi = exp(b + 1.96 * s), se = s, np = nobs(m))
}
k <- c("gk1", "gk2")
PY <- rbind(
  pay("lw", "g", "eas", k, c("k1", "k2"))[, unit := "day"],
  pay("lh", "g", "eas", k, c("k1", "k2"))[, unit := "hour"],
  pay("lw", "g + female", "eas", "female", "women")[, unit := "sex"]
)
IN <- rbind(
  pay("lw", "g", hs, k, c("k1", "k2"))[, unit := "day"],
  pay("lh", "g", hs, k, c("k1", "k2"))[, unit := "hour"],
  pay("lw", "g + female", hs, "female", "women")[, unit := "sex"]
)[, .(group, unit, inhouse = ratio, ilo = rlo, ihi = rhi)]
PY <- merge(PY, IN, by = c("group", "unit"))

# Hours of a casual day by age: all, and persons who usually work one day in a week
d[, age3 := fcase(age <= 13, "10-13", age <= 17, "14-17", default = "18-64")]
HR <- rbind(
  d[!is.na(hd), .(sample = "all", n = .N, median = wq(hd, wgt), p75 = wq(hd, wgt, .75), mean = weighted.mean(pmin(hd, 16), wgt)), by = age3],
  d[!is.na(hd) & g_day == 1, .(sample = "one day", n = .N, median = wq(hd, wgt), p75 = wq(hd, wgt, .75), mean = weighted.mean(pmin(hd, 16), wgt)), by = age3]
)[order(sample, age3)]
fwrite(HR, file.path(EST, "casual_hours.csv"))
print(HR)

# ------------------------------------------------------------------------------
# 3. Productivity on the family farm, estimated for two age groups at once
# ------------------------------------------------------------------------------
E <- list(
  day = theta_multi(Z, Z[, .(k1 = d59 + d1013, k2 = d1417)], Z$dad + Z$hired),
  hour = theta_multi(Z, Z[, .(k1 = na0(h1), k2 = na0(h2))], na0(Z$ha_) + Z$hired),
  sex = theta_multi(Z, Z[, .(women = df, children = dkid)], Z$dm + Z$hired)
)
R <- rbindlist(lapply(names(E), function(u) {
  e <- E[[u]]
  x <- cbind(e$est, unit = u, beta = e$beta, J = e$J, df = e$df, p = e$p, n = e$n)
  x <- merge(x, PY[unit == u], by = c("group", "unit"), all.x = TRUE, sort = FALSE)
  # distance test: productivity ratio equal to the pay ratio
  x[, p_equal := sapply(seq_len(.N), function(i) {
    if (is.na(ratio[i])) return(NA_real_)
    pchisq(e$q(match(group[i], e$est$group), ratio[i]), 1, lower.tail = FALSE)
  })]
  j <- match(c("k1", "k2"), x$group)
  x[, p_both := if (u == "sex") NA_real_ else pchisq(e$q(match(c("k1", "k2"), e$est$group), ratio[j]), 2, lower.tail = FALSE)]
  x
}))
fwrite(R, file.path(EST, "productivity_pay.csv"))
print(R[, .(unit, group, theta, lo, hi, beta, J, p, ratio, inhouse, p_equal, p_both)], digits = 3)

# Pay by hour without limits on the hours of a casual day
d[, lh0 := lw - log(hd)]
HL <- pay("lh0", "g", "eas", k, c("k1", "k2"))
HL[, p_equal := sapply(1:2, function(i) pchisq(E$hour$q(i, ratio[i]), 1, lower.tail = FALSE))]
fwrite(HL, file.path(EST, "hour_limits.csv"))
print(HL, digits = 3)

# The comparison by day under other controls and samples
ALT <- list(
  schooling = list(Z, paste(CTRL, "+ admean")),
  fertiliser = list(Z, paste(CTRL, "+ lf + nof")),
  late = list(Z[year >= 2016], CTRL)
)
RA <- rbindlist(lapply(names(ALT), function(u) {
  D <- ALT[[u]][[1]]
  e <- theta_multi(D, D[, .(k1 = d59 + d1013, k2 = d1417)], D$dad + D$hired, ctrl = ALT[[u]][[2]])
  r <- PY[unit == "day"][match(c("k1", "k2"), group), ratio]
  cbind(
    e$est, version = u, beta = e$beta, J = e$J, p = e$p, n = e$n,
    p_equal = sapply(1:2, function(k) pchisq(e$q(k, r[k]), 1, lower.tail = FALSE)),
    p_both = pchisq(e$q(1:2, r), 2, lower.tail = FALSE)
  )
}))
fwrite(RA, file.path(EST, "productivity_pay_versions.csv"))
print(RA, digits = 3)

# ------------------------------------------------------------------------------
# 4. Elasticity of substitution between adults and children
# ------------------------------------------------------------------------------
# CES index of adult and child days, (A^r + w K^r)^(1/r) with r = (e - 1) / e. In logs 1/r only rescales
# the elasticity of output, so that the objective is that of theta_iv() with A^r and K^r.
S <- rbindlist(lapply(c(1.25, 1.5, 2, 3, 5, 10, Inf), function(e) {
  r <- if (is.infinite(e)) 1 else (e - 1) / e
  D <- copy(Z)[, `:=`(ar = (dad + hired)^r, kr = dkid^r)]
  m <- theta_iv(D, IV0, grid = seq(0, 3, .05), kid = "kr", base = "ar")
  data.table(elasticity = e, weight = m$theta, beta = m$beta * r, J = m$J, p = m$p)
}))
S[, distance := J - min(J)]
fwrite(S, file.path(EST, "substitution.csv"))
print(S, digits = 3)
