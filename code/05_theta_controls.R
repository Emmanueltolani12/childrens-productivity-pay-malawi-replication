# 05_theta_controls.R -- How theta depends on the controls, on the limit of four workers per plot and task, and on
#   dropping farms without adult labour.
# Input:  farms.rds, households.rds, persons.rds
# Output: theta_controls.csv (Table 4)

# ------------------------------------------------------------------------------
# 1. Setup, data and schooling of adults
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
Z <- readRDS(file.path(CLEAN, "farms.rds"))
H <- readRDS(file.path(CLEAN, "households.rds"))
P <- readRDS(file.path(CLEAN, "persons.rds"))
Z <- merge(Z, H[, .(s, hid, adgrade, lcons)], by = c("s", "hid"), all.x = TRUE)
Z <- merge(
  Z,
  P[age >= 18 & !is.na(grade), .(admean = mean(grade)), by = .(s, hid)],
  by = c("s", "hid"),
  all.x = TRUE
)
Z[is.na(adgrade), adgrade := -1]
Z[is.na(admean), admean := -1]
Z[is.na(hg), hg := -1]
Z[, workers := b1 + g1 + b2 + g2 + am + af + ol]

# ------------------------------------------------------------------------------
# 2. Estimates
# ------------------------------------------------------------------------------
# GMM result and label -> one row
sh <- function(r, l) {
  data.table(
    spec = l,
    theta = r$theta,
    lo = r$lo,
    hi = r$hi,
    beta = r$beta,
    blo = r$blo,
    bhi = r$bhi,
    J = r$J,
    df = r$df,
    p = r$p,
    n = r$n
  )
}
R <- rbind(
  sh(theta_iv(Z, IV0), "main"),
  sh(theta_iv(Z, IV0, "lha + I(lha^2)"), "land only"),
  sh(
    theta_iv(Z, IV0, paste(CTRL, "+ I(lha^3) + I(hage^3) + hfem:hage + hfem:lha + factor(hg)")),
    "flexible controls"
  ),
  sh(theta_iv(Z, IV0, paste(CTRL, "+ admean")), "mean schooling of adults added"),
  sh(theta_iv(Z, IV0, paste(CTRL, "+ adgrade")), "highest schooling among adults added"),
  sh(theta_iv(Z[year >= 2016], IV0), "rosters of up to twelve workers (2016-24)"),
  sh(theta_iv(Z[year < 2016], IV0), "rosters of up to four workers (2010-13)"),
  sh(theta_iv(Z[workers <= 4], IV0), "households with at most four members of working age"),
  sh(theta_iv(Z[dad + hired > 0], IV0), "farms with adult labour")
)
fwrite(R, file.path(EST, "theta_controls.csv"))
print(R)
