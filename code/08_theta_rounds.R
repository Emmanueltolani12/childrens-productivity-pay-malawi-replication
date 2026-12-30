# 08_theta_rounds.R -- Theta without the panel round of 2019, whose labour module has gaps, and for rural farms only.
# Input:  farms.rds, households.rds
# Output: theta_rounds.csv (Table 4)

# ------------------------------------------------------------------------------
# 1. Setup and data
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
Z <- readRDS(file.path(CLEAN, "farms.rds"))
if (!"rural" %in% names(Z)) {
  Z <- merge(
    Z,
    readRDS(file.path(CLEAN, "households.rds"))[, .(s, hid, rural)],
    by = c("s", "hid"),
    all.x = TRUE
  )
}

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
    J = r$J,
    p = r$p,
    n = r$n
  )
}
R <- rbind(
  sh(theta_iv(Z[s != "ph19"], IV0), "without the 2019 panel round"),
  sh(theta_iv(Z[rural == 1], IV0), "rural farms")
)
fwrite(R, file.path(EST, "theta_rounds.csv"))
print(R)
