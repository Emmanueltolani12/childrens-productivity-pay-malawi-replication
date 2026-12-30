# 06_value_controls.R -- Value of a child's farm day and the output that rests on it under different controls, and
#   with reported days taken at face value.
# Input:  farms.rds, persons.rds, theta_ml.csv, theta_ml_profile.csv,
#         theta_reported.csv
# Output: value_controls.csv (Table 6, Figure 3B), members_controls.csv (Table 3)

# ------------------------------------------------------------------------------
# 1. Setup and data
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
Z <- readRDS(file.path(CLEAN, "farms.rds"))
P <- readRDS(file.path(CLEAN, "persons.rds"))
Z <- merge(
  Z,
  P[age >= 18 & !is.na(grade), .(admean = mean(grade)), by = .(s, hid)],
  by = c("s", "hid"),
  all.x = TRUE
)
Z[is.na(admean), admean := -1]
# Children aged 10-17 of the head by age and sex, and other children. A child of the head is coded so
# and has a parent in the household: in 2010 many grandchildren are coded as children.
P[, own := rel %in% 3 & (mumhere %in% 1 | dadhere %in% 1)]
N <- P[
  age %between% c(10, 17),
  .(
    ob1 = sum(age <= 13 & female == 0 & own),
    og1 = sum(age <= 13 & female == 1 & own),
    ob2 = sum(age >= 14 & female == 0 & own),
    og2 = sum(age >= 14 & female == 1 & own),
    oth = sum(!own)
  ),
  by = .(s, hid)
]
Z <- merge(Z, N, by = c("s", "hid"), all.x = TRUE)
for (v in c("ob1", "og1", "ob2", "og2", "oth")) {
  set(Z, which(is.na(Z[[v]])), v, 0)
} # the head's own children and others

# ------------------------------------------------------------------------------
# 2. Value and loss measures
# ------------------------------------------------------------------------------
K <- Z[dkid > 0 & !is.na(cons24)]
A <- K$dad + K$hired
rc <- K$cons24
# beta, theta -> value of a day and losses on farms where children work
val <- function(b, t) {
  L <- A + t * K$dkid
  ls <- pmin(K$yr, rc) * (1 - (A / L)^b)
  c(
    day = wq(b * t * K$yr / L, K$wgt),
    adult = wq(b * K$yr / L, K$wgt),
    loss = 100 * sum(K$wgt * ls) / sum(K$wgt * pmin(K$yr, rc)),
    cons = 100 * sum(K$wgt * ls) / sum(K$wgt * rc),
    kwacha = sum(K$wgt * ls) / sum(K$wgt),
    perday = sum(K$wgt * ls) / sum(K$wgt * K$dkid)
  )
}
# Controls, instruments -> GMM result and values over the joint 95% region of theta and beta
pf <- function(ctrl, inst = IV0, d = Z, fe = "eas") {
  r <- theta_iv(d, inst, ctrl, fe = fe)
  list(r = r, S = over(r$reg, val))
}
# Label, theta, beta, values over the set -> one row with ranges
row <- function(n, t, b, S) {
  v <- val(b, t)
  o <- data.table(spec = n, theta = t, beta = b)
  for (k in names(v)) {
    set(o, j = k, value = v[k])
    set(o, j = paste0(k, "_lo"), value = if (is.null(S)) NA_real_ else min(S[k, ]))
    set(o, j = paste0(k, "_hi"), value = if (is.null(S)) NA_real_ else max(S[k, ]))
  }
  o
}

# ------------------------------------------------------------------------------
# 3. Value under each specification
# ------------------------------------------------------------------------------
sp <- list(
  main = CTRL,
  "flexible controls" = paste(CTRL, "+ I(lha^3) + I(hage^3) + hfem:hage + hfem:lha + factor(hg)"),
  "mean schooling of adults added" = paste(CTRL, "+ admean"),
  "fertiliser held constant" = paste(CTRL, "+ lf + nof")
)
V <- rbindlist(lapply(names(sp), function(n) {
  x <- pf(sp[[n]])
  row(n, x$r$theta, x$r$beta, x$S)
}))
x <- pf(paste(CTRL, "+ oth"), c("ob1", "og1", "ob2", "og2", "am", "af"))
V <- rbind(V, row("own children", x$r$theta, x$r$beta, x$S))
# the same households over time: panel farms, effects of household and round
x <- pf(
  paste(CTRL, "+ s"),
  c("k1013", "k1417", "am", "af"),
  Z[substr(s, 1, 2) == "ph"][, `:=`(k1013 = b1 + g1, k1417 = b2 + g2)][],
  "line"
)
V <- rbind(V, row("household effects", x$r$theta, x$r$beta, x$S))
for (k in c("theta", "theta_inputs")) {
  m <- fread(file.path(EST, paste0("", k, "_ml.csv")))
  q <- fread(file.path(EST, paste0("", k, "_ml_region.csv")))
  V <- rbind(V, row(m$spec, m$theta, m$beta, over(q, val)))
}
r <- fread(file.path(EST, "theta_reported.csv"))[1]
V <- rbind(V, row("reported days at face value", r$theta, r$beta, NULL))
fwrite(V, file.path(EST, "value_controls.csv"))
print(V)

# ------------------------------------------------------------------------------
# 4. One more member with and without the schooling of adults
# ------------------------------------------------------------------------------
M <- rbindlist(
  lapply(c(main = "", mean = "+ admean"), function(a) {
    f <- feols(
      as.formula(paste("ly ~ I(b1+g1) + I(b2+g2) + I(am+af) + I(b59+g59) +", CTRL, a, "| eas")),
      Z,
      cluster = ~ea
    )
    data.table(
      member = c("10-13", "14-17", "18-64", "5-9", "0-4"),
      b = coef(f)[c("I(b1 + g1)", "I(b2 + g2)", "I(am + af)", "I(b59 + g59)", "k4")],
      se = se(f)[c("I(b1 + g1)", "I(b2 + g2)", "I(am + af)", "I(b59 + g59)", "k4")]
    )
  }),
  idcol = "ctrl"
)
fwrite(M, file.path(EST, "members_controls.csv"))
print(M)
# Days and number of children per farm that uses them
cat(
  "days of children per farm using them",
  K[, weighted.mean(dkid, wgt)],
  "children 10-17 per such farm",
  K[, weighted.mean(b1 + g1 + b2 + g2, wgt)],
  "\n"
)
