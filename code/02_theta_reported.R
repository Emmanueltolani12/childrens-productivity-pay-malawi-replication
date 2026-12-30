# 02_theta_reported.R -- Comparison: theta when reported days are taken as exact (between households, within
#   households, across plots of one household), placement of children's days, and pay ratios.
# Input:  farms.rds, plots_est.rds, households.rds, persons.rds, labour.rds, plots_hired.rds
# Output: theta_reported.csv (Table A3), plot_placement.csv (Table A5),
#         pay.csv (Tables 2, 7, A7, A8)

# ------------------------------------------------------------------------------
# 1. Setup, data and plot controls
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
setFixest_nthreads(3)
Z <- readRDS(file.path(CLEAN, "farms.rds"))
Y <- readRDS(file.path(CLEAN, "plots_est.rds"))
H <- readRDS(file.path(CLEAN, "households.rds"))
P <- readRDS(file.path(CLEAN, "persons.rds"))
Z[, ad := dad + hired]
Y[, ad := dad + hired]
# Plots of households with several plots; controls include crop shares (maize omitted)
D <- Y[nplots > 1 & y > 0 & ad > 0]
cs <- setdiff(grep("^c_", names(Y), value = TRUE), "c_maize")
X <- paste(
  c("lha", "lf", "nof", "org", "pest", "i(soilq)", "i(soil)", "measured", cs),
  collapse = "+"
)

# ------------------------------------------------------------------------------
# 2. Theta from reported days: farms and plots
# ------------------------------------------------------------------------------
# Store one theta_nls result under a label and print it
R <- list()
add <- function(lab, r) {
  R[[lab]] <<- data.table(
    spec = lab,
    unit = names(r$theta),
    theta = r$theta,
    se = r$se,
    beta = r$beta,
    bse = r$bse,
    n = r$n
  )
  print(R[[lab]])
}
add("farms, area by round effects", theta_nls(Z, "ad", "dkid", CTRL, "eas"))
add(
  "farms, household effects",
  theta_nls(Z[substr(s, 1, 2) == "ph"], "ad", "dkid", CTRL, "line + s")
)
add("plots of one household and season", theta_nls(D, "ad", "dkid", X, "hs"))
# Limit child days to r times adult days (child share at most 3/4 or 1/2)
for (r in c(3, 1)) {
  d <- D[ad >= 5 & dkid <= r * ad]
  d <- d[, if (.N > 1) .SD, by = hs]
  add(
    paste("plots, five adult days or more, child share at most", r),
    theta_nls(d, "ad", "dkid", X, "hs")
  )
}
# Drop harvest days (task 44) from family labour
add("plots without harvest work", {
  d <- copy(D)
  L <- readRDS(file.path(CLEAN, "labour.rds"))[
    act != 44,
    .(kn = sum(days[age < 18]), an = sum(days[age >= 18])),
    by = .(s, hid, plot)
  ]
  d <- merge(d, L, by = c("s", "hid", "plot"), all.x = TRUE)
  d[, `:=`(kn = na0(kn), an = na0(an) + hired)]
  theta_nls(d, "an", "kn", X, "hs")
})
# Days of women and of children relative to men's days, plots without hired labour
D[, men := dm]
add("women and children against men", theta_nls(D[hired == 0], "men", c("df", "dkid"), X, "hs"))
fwrite(rbindlist(R), file.path(EST, "theta_reported.csv"))

# ------------------------------------------------------------------------------
# 3. Which plots of a farm children work on
# ------------------------------------------------------------------------------
q <- rbindlist(lapply(
  c(
    "soilq == 1",
    "soilq == 3",
    "measured",
    "lha",
    "pest",
    "org",
    "c_tobacco",
    "c_groundnut",
    "c_maize"
  ),
  function(v) {
    d <- copy(D)
    d[, v_ := as.numeric(eval(parse(text = v)))]
    m <- feols(
      as.formula(paste("dkid ~ v_ + ad", if (v != "lha") "+ lha" else "", "| hs")),
      d,
      cluster = ~ea
    )
    data.table(plot = v, b = coef(m)["v_"], se = se(m)["v_"], n = nobs(m))
  }
))
fwrite(q, file.path(EST, "plot_placement.csv"))
print(q)

# ------------------------------------------------------------------------------
# 4. Pay ratios: casual work and hired farm work
# ------------------------------------------------------------------------------
# Casual work pay reported by persons aged 10-64, rural households
d <- merge(
  P[y_gan == 1 & g_pay > 0 & age %between% c(10, 64), .(s, hid, age, female, g_pay)],
  H[dupl == 0 & rural == 1, .(s, hid, ea, eas, year)],
  by = c("s", "hid")
)
d[, `:=`(
  lw = log(g_pay),
  g = factor(
    fcase(
      age <= 13 , "a1013" , age <= 17 , "a1417" , age <= 24 , "a1824" ,
      default = "a2564"
    ),
    levels = c("a2564", "a1013", "a1417", "a1824")
  )
)]
# Drop pay more than 20 times above or below the median of the round
d[, r := lw - median(lw), by = s]
d <- d[abs(r) <= log(20) + 1e-9]
# Log pay regression -> pay ratios with 95% intervals
pw <- function(m, nm) {
  data.table(
    source = nm,
    term = names(coef(m)),
    ratio = exp(coef(m)),
    lo = exp(coef(m) - 1.96 * se(m)),
    hi = exp(coef(m) + 1.96 * se(m)),
    n = nobs(m)
  )
}
W <- rbind(
  pw(feols(lw ~ g + female | eas, d, cluster = ~ea), "casual work, area by round"),
  pw(feols(lw ~ g + female | eas^hid, d, cluster = ~ea), "casual work, same household"),
  rbindlist(lapply(c(2010, 2013, 2016, 2019, 2024), function(y_) {
    pw(feols(lw ~ g + female | eas, d[year == y_], cluster = ~ea), paste("casual work", y_))
  }))
)
# Pay of hired workers as reported by farmers; columns are ordered men, women, children
h <- readRDS(file.path(CLEAN, "plots_hired.rds"))
hw <- melt(
  h,
  id = c("s", "hid", "plot"),
  measure = patterns("^hd", "^hw"),
  value.name = c("dd", "ww")
)
hw[, who := c("aman", "woman", "child")[(as.integer(variable) - 1) %/% 3 + 1]]
# question 46 covers the whole season; 47 and 48 are its parts and count where 46 is not reported
hw[, part := (as.integer(variable) - 1) %% 3]
hw[, whole := any(part == 0 & dd > 0 & ww > 0, na.rm = TRUE), by = .(s, hid, plot, who)]
hw <- hw[part == 0 | !whole]
hw <- merge(hw[dd > 0 & ww > 0], H[dupl == 0 & rural == 1, .(s, hid, ea, eas)], by = c("s", "hid"))
hw[, lw := log(ww)][, r := lw - median(lw), by = s]
W <- rbind(
  W,
  pw(feols(lw ~ who | eas, hw[abs(r) <= log(20) + 1e-9], cluster = ~ea), "paid by farmers (under 15)")
)
fwrite(W, file.path(EST, "pay.csv"))
print(W)
