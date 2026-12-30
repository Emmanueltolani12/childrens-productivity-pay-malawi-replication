# 07_farm_sample.R -- The farm sample by round (weighted means; panel rounds together), children's share of labour and
#   hours per working day.
# Input:  farms.rds, labour.rds
# Output: sample.csv (Table 1), hours.csv (Tables 2, 4)

# ------------------------------------------------------------------------------
# 1. Setup
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
Z <- readRDS(file.path(CLEAN, "farms.rds"))
# Weighted mean, ignoring missing values
wm <- function(x, w) sum(x * w, na.rm = TRUE) / sum(w[!is.na(x)])

# ------------------------------------------------------------------------------
# 2. Sample means by round
# ------------------------------------------------------------------------------
D <- Z[,
  .(
    farms = .N,
    areas = uniqueN(ea),
    ha = wm(ha, wgt),
    out = wq(yr, wgt),
    use = 100 * wm(dkid > 0, wgt),
    dkid = wm(dkid, wgt),
    dkid_use = wm(dkid[dkid > 0], wgt[dkid > 0]),
    d59 = wm(d59, wgt),
    d1013 = wm(d1013, wgt),
    d1417 = wm(d1417, wgt),
    dad = wm(dad, wgt),
    hired = wm(hired, wgt),
    anyh = 100 * wm(hired > 0, wgt),
    k4 = wm(k4, wgt),
    k59 = wm(b59 + g59, wgt),
    k1 = wm(b1 + g1, wgt),
    k2 = wm(b2 + g2, wgt),
    ad = wm(am + af, wgt),
    ol = wm(ol, wgt),
    hfem = 100 * wm(hfem, wgt),
    hage = wm(hage, wgt),
    fkg = wm(fkg, wgt)
  ),
  by = .(p = fifelse(substr(s, 1, 2) == "ph", "panel", as.character(year)))
]
fwrite(D, file.path(EST, "sample.csv"))
print(t(D))

# ------------------------------------------------------------------------------
# 3. Children's share of labour and hours per day
# ------------------------------------------------------------------------------
L <- readRDS(file.path(CLEAN, "labour.rds"))[days > 0 & hrs > 0 & age >= 5]
L <- merge(L, Z[, .(s, hid, wgt)], by = c("s", "hid"))
z <- data.table(
  share = 100 * Z[, sum(wgt * dkid) / sum(wgt * (dkid + dad + hired))],
  hours_child = L[age < 18, sum(wgt * hrs) / sum(wgt * days)],
  hours_adult = L[age >= 18, sum(wgt * hrs) / sum(wgt * days)],
  seasons = nrow(Z)
)
fwrite(z, file.path(EST, "hours.csv"))
print(z)
