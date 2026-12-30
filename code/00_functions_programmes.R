# 00_functions_programmes.R -- Children's work, school attendance and harvests in years in which a household receives
#   the government cash transfer, a job in public works or an input coupon. Sourced, not run.
# Input:  children.rds, households.rds, programmes.rds
# Output: none (defines kids_by_household, in_panel and in_cross)

suppressMessages(library(fixest))
setFixest_notes(FALSE)
setFixest_nthreads(3)
PR <- c("sct", "works", "coupon")
K <- readRDS(file.path(CLEAN, "children.rds"))
H <- readRDS(file.path(CLEAN, "households.rds"))
R <- readRDS(file.path(CLEAN, "programmes.rds"))
K <- merge(K, R, by = c("s", "hid"))
# Model, outcome, version -> table of the coefficients of the programmes
out <- function(m, y, v, p = PR, d = NULL) {
  ct <- coeftable(m)
  p <- intersect(p, rownames(ct))
  data.table(
    outcome = y,
    version = v,
    programme = p,
    b = ct[p, 1],
    se = ct[p, 2],
    p = ct[p, 4],
    n = nobs(m),
    mean = mean(d[[y]][obs(m)])
  )
}

# ------------------------------------------------------------------------------
# 1. Rural children aged 10-17 of the panel, one row per household and round
# ------------------------------------------------------------------------------
# Children's days on the farm are not used in 2010, because harvest work was attached to other
# households. A household that splits off counts as a new one.
kids_by_household <- function() {
  Q <- K[
    panel == 1 & rural == 1 & age %between% c(10, 17),
    .(
      farm_days = mean(sdays, na.rm = TRUE),
      farm_any = 100 * mean(season, na.rm = TRUE),
      casual = 100 * mean(y_gan, na.rm = TRUE),
      casual_days = mean(fifelse(is.na(y_gan), NA_real_, pmin(na0(gan_days), 250)), na.rm = TRUE),
      attend = 100 * mean(attend, na.rm = TRUE),
      nk = .N,
      ma = mean(age),
      mf = mean(female)
    ),
    by = .(s, hid)
  ]
  Q <- merge(
    Q,
    H[, .(s, hid, line, year, ea, district, region, iy, im, size, k04, k59, adults, old, lland, hfem, hage)],
    by = c("s", "hid")
  )
  Q <- merge(Q, R, by = c("s", "hid"))
  Q[s == "ph10", c("farm_days", "farm_any") := NA_real_]
  Q[, rmo := paste(region, iy, im)]
  # Receipt in the next survey round, for a check with programmes that had not yet arrived
  yr <- c(2010, 2013, 2016, 2019, 2024)
  Q[, after := yr[match(year, yr) + 1]]
  N <- merge(H[panel == 1, .(s, hid, line, after = year)], R, by = c("s", "hid"))[!is.na(line)]
  setnames(N, PR, paste0(PR, "_next"))
  merge(Q, N[, c("line", "after", paste0(PR, "_next")), with = FALSE], by = c("line", "after"), all.x = TRUE)
}

# ------------------------------------------------------------------------------
# 2. Same households over time, and a check with programmes of the next round
# ------------------------------------------------------------------------------
X <- "+ nk + ma + mf + size + k04 + k59 + adults + old + lland + hfem + hage + I(hage^2) | line + rmo"
# Household-round data Q, outcomes ys -> coefficients of the programmes
in_panel <- function(Q, ys) {
  P <- rbindlist(lapply(ys, function(y) {
    a <- feols(as.formula(paste(y, "~", paste(PR, collapse = "+"), X)), Q, cluster = ~ea)
    b <- feols(
      as.formula(paste(y, "~", paste(c(PR, paste0(PR, "_next")), collapse = "+"), X)),
      Q,
      cluster = ~ea
    )
    r <- rbind(out(a, y, "same year", PR, Q), out(b, y, "next round", paste0(PR, "_next"), Q))
    # Households of the estimate whose receipt changes between rounds
    u <- list("same year" = Q[obs(a)], "next round" = Q[obs(b)])
    r[, switch := mapply(function(v, w) u[[w]][, uniqueN(get(v)), by = line][V1 > 1, .N], programme, version)]
    r[]
  }))
  P[]
}

# ------------------------------------------------------------------------------
# 3. Neighbours in the cross-sections
# ------------------------------------------------------------------------------
in_cross <- function(ys) {
  C <- K[rural == 1 & s %in% c("cs16", "cs19", "cs24") & age %between% c(10, 17)]
  C[, `:=`(
    farm_days = sdays,
    farm_any = 100 * season,
    casual = 100 * y_gan,
    casual_days = pmin(na0(gan_days), 250),
    att = 100 * attend
  )]
  XC <- paste(
    "+ nk + size + k04 + k59 + adults + old + lland + noland + hfem + hage + I(hage^2) + hgrade +",
    "orphan + factor(im) | ea^s + age^female"
  )
  C[, nk := .N, by = .(s, hid)]
  W <- rbindlist(lapply(ys, function(y) {
    m <- feols(as.formula(paste(y, "~ sct + works", XC)), C, weights = ~wgt, cluster = ~ea)
    out(m, y, "neighbours", c("sct", "works"), C)
  }))
  W[]
}
