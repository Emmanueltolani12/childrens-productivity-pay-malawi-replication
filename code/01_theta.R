# 01_theta.R -- Main estimates: days and output with one more household member, and the child-to-adult ratio theta by
#   GMM with household composition as instruments, with variants.
# Input:  farms.rds, plots_est.rds, households.rds, persons.rds, labour.rds
# Output: members.csv (Table A6), members_pooled.csv (Table 3),
#         theta_iv.csv (Table 4), theta_profile.csv (Figure 3A), theta_main.rds

# ------------------------------------------------------------------------------
# 1. Setup and data
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
setFixest_nthreads(3)
Z <- readRDS(file.path(CLEAN, "farms.rds"))
Y <- readRDS(file.path(CLEAN, "plots_est.rds"))
H <- readRDS(file.path(CLEAN, "households.rds"))
P <- readRDS(file.path(CLEAN, "persons.rds"))
# Store one GMM result under a label and print it
out <- list()
add <- function(lab, r) {
  out[[lab]] <<- data.table(
    spec = lab,
    theta = r$theta,
    lo = r$lo,
    hi = r$hi,
    beta = r$beta,
    J = r$J,
    df = r$df,
    p = r$p,
    n = r$n,
    swlo = r$swlo,
    swhi = r$swhi
  )
  print(out[[lab]])
}

# ------------------------------------------------------------------------------
# 2. One more member: days and output
# ------------------------------------------------------------------------------
# Members by age and sex, and controls; effects of enumeration area by round
comp <- c("k4", "b59", "g59", "b1", "g1", "b2", "g2", "am", "af", "ol")
ct <- "lha + I(lha^2) + hfem + hage + I(hage^2) + hg"
RF <- rbindlist(lapply(c("dkid", "dad", "hired", "ly", "lf"), function(v) {
  m <- feols(
    as.formula(paste(v, "~", paste(comp, collapse = "+"), "+", ct, "| eas")),
    Z,
    cluster = ~ea
  )
  data.table(outcome = v, member = comp, b = coef(m)[comp], se = se(m)[comp], n = nobs(m))
}))
fwrite(RF, file.path(EST, "members.csv"))
print(dcast(RF, member ~ outcome, value.var = "b"))
# Pooled age groups; effects of area by round (eas) or, in the panel, household (line)
Z[, `:=`(k59 = b59 + g59, k1013 = b1 + g1, k1417 = b2 + g2, a1864 = am + af)]
RP <- rbindlist(lapply(c("dkid", "dad", "ly"), function(v) {
  rbindlist(lapply(c("eas", "line"), function(e) {
    d <- if (e == "line") Z[substr(s, 1, 2) == "ph"] else Z
    m <- feols(
      as.formula(paste(
        v,
        "~ k4 + k59 + k1013 + k1417 + a1864 + ol +",
        ct,
        if (e == "line") "| line + s" else "| eas"
      )),
      d,
      cluster = ~ea
    )
    k <- c("k4", "k59", "k1013", "k1417", "a1864", "ol")
    data.table(outcome = v, effects = e, member = k, b = coef(m)[k], se = se(m)[k], n = nobs(m))
  }))
}))
fwrite(RP, file.path(EST, "members_pooled.csv"))
print(dcast(RP[outcome == "ly"], member ~ effects, value.var = c("b", "se")))

# ------------------------------------------------------------------------------
# 3. GMM estimate of theta, main specification
# ------------------------------------------------------------------------------
m0 <- theta_iv(Z, IV0, boot = 500)
add("main", m0)
saveRDS(m0, file.path(FIT, "theta_main.rds"))
cat("set of Stock and Wright", m0$swlo, m0$swhi, "\n")
fwrite(m0$prof, file.path(EST, "theta_profile.csv"))
cat(
  "elasticity",
  m0$beta,
  m0$blo,
  m0$bhi,
  " bootstrap theta",
  quantile(m0$boot[, 1], c(.025, .5, .975), na.rm = TRUE),
  "\n"
)

# ------------------------------------------------------------------------------
# 4. GMM variants: instruments, controls, labour measure and subsamples
# ------------------------------------------------------------------------------
add("ages59", theta_iv(Z, c(IV0, "b59", "g59")))
add("only1417", theta_iv(Z, c("b2", "g2", "am", "af")))
add("only1013", theta_iv(Z, c("b1", "g1", "am", "af")))
add("fert", theta_iv(Z, IV0, ctrl = paste(CTRL, "+ lf + nof")))
add("famonly", theta_iv(Z, IV0, base = "dad"))
add("early", theta_iv(Z[year <= 2013], IV0))
add("late", theta_iv(Z[year > 2013], IV0))
add(
  "panel",
  theta_iv(
    Z[substr(s, 1, 2) == "ph"],
    c("k1013", "k1417", "am", "af"),
    ctrl = paste(CTRL, "+ s"),
    fe = "line"
  )
)
add("boys", theta_iv(Z[g1 + g2 == 0], c("b1", "b2", "am", "af")))
add("girls", theta_iv(Z[b1 + b2 == 0], c("g1", "g2", "am", "af")))
# Hours instead of days, in units of six hours, on the plots whose harvest is counted
W <- readRDS(file.path(CLEAN, "plots_est.rds"))[, .(s, hid, plot)]
W <- merge(readRDS(file.path(CLEAN, "labour.rds")), W, by = c("s", "hid", "plot"))[,
  .(h = sum(hrs[age < 18]) / 6, ha_ = sum(hrs[age >= 18]) / 6),
  by = .(s, hid)
]
Z <- merge(Z, W, by = c("s", "hid"), all.x = TRUE)
add("hours", theta_iv(Z[!is.na(h)], IV0, kid = "h", base = c("ha_", "hired")))
fwrite(rbindlist(out), file.path(EST, "theta_iv.csv"))
