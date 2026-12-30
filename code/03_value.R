# 03_value.R -- Age profile, value of a child's day by round and crop, farm types, and output and poverty without
#   children's farm work.
# Input:  farms.rds, plots_est.rds, households.rds, persons.rds, children.rds, theta_main.rds
# Output: age_profile.csv (Figure 1B, Table A4), days_by_age.csv (Figure 1A),
#         value_day.csv (Table A8, Figure 4), crops.csv (Table A10),
#         groups.csv (Table A11), without.csv (Table A8)

# ------------------------------------------------------------------------------
# 1. Setup, data and main estimate
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
setFixest_nthreads(3)
Z <- readRDS(file.path(CLEAN, "farms.rds"))
Y <- readRDS(file.path(CLEAN, "plots_est.rds"))
H <- readRDS(file.path(CLEAN, "households.rds"))
P <- readRDS(file.path(CLEAN, "persons.rds"))
K <- readRDS(file.path(CLEAN, "children.rds"))
m0 <- readRDS(file.path(FIT, "theta_main.rds"))
th <- m0$theta
be <- m0$beta
# Bootstrap draws of theta and beta from the main estimate, and the weights of the enumeration areas
# in each draw (bw: one row per area, one column per draw)
B <- as.data.table(m0$boot)
setnames(B, c("th", "be"))
bw <- m0$bootw[, !is.na(B$th)]
B <- na.omit(B)
rownames(bw) <- m0$clusters
# 95% percentile interval
q2 <- function(x) quantile(x, c(.025, .975), na.rm = TRUE)

# ------------------------------------------------------------------------------
# 2. One more member of each age: days worked and output
# ------------------------------------------------------------------------------
br <- c(-1, 1, 3, 5, 7, 9, 11, 13, 15, 17, 24, 44, 64, 120)
lb <- c("a00", "a02", "a04", "a06", "a08", "a10", "a12", "a14", "a16", "a18", "a25", "a45", "a65")
pp <- P[!is.na(age)]
pp[, bin := cut(age, br, labels = lb)]
cn <- dcast(pp, s + hid ~ bin, fun.aggregate = length, value.var = "age")
dy <- dcast(pp, s + hid ~ bin, fun.aggregate = sum, value.var = "sdays")
E <- merge(Z, cn, by = c("s", "hid"))
AP <- rbindlist(lapply(c("ly", "dkid", "dad"), function(v) {
  m <- feols(
    as.formula(paste(
      v,
      "~",
      paste(lb, collapse = "+"),
      "+ lha + I(lha^2) + hfem + hage + I(hage^2) + hg | eas"
    )),
    E,
    cluster = ~ea
  )
  data.table(
    outcome = v,
    bin = lb,
    from = br[-length(br)] + 1,
    to = br[-1],
    b = coef(m)[lb],
    se = se(m)[lb]
  )
}))
fwrite(AP, file.path(EST, "age_profile.csv"))
print(AP[outcome == "ly"])
# Mean days and share working by age, persons of farm households
rep <- merge(pp[age < 65], Z[, .(s, hid, wgt)], by = c("s", "hid"))[,
  .(days = weighted.mean(sdays, wgt), work = weighted.mean(sdays > 0, wgt)),
  by = age
][order(age)]
fwrite(rep, file.path(EST, "days_by_age.csv"))

# ------------------------------------------------------------------------------
# 3. Value of a child's day and casual pay by round (2024 prices)
# ------------------------------------------------------------------------------
# Farms, theta, beta -> value of a child's day on each farm
val <- function(d, t, b) t * b * d$yr / (d$dad + d$hired + t * d$dkid)
# without the 2019 round of the panel, in which days of work are incomplete
d <- Z[dkid > 0 & s != "ph19"]
V <- d[,
  {
    v <- val(.SD, th, be)
    a <- v / th
    .(child = wq(v, wgt), adult = wq(a, wgt), farms = .N)
  },
  by = year
][order(year)]
# Bootstrap interval of the median value: theta, beta and the farms change with the areas drawn
bb <- sapply(d[, sort(unique(year))], function(y_) {
  x <- d[year == y_]
  k <- match(x$ea, rownames(bw))
  q2(sapply(seq_len(nrow(B)), function(i) wq(val(x, B$th[i], B$be[i]), x$wgt * na0(bw[k, i]))))
})
V[, `:=`(lo = bb[1, ], hi = bb[2, ])]
# Median pay for a day of casual work by age group: cross-sections and the panel round of 2013
PY <- merge(
  P[y_gan == 1 & g_pay > 0, .(s, hid, age, g_pay)],
  H[rural == 1 & s %in% c("cs10", "ph13", "cs16", "cs19", "cs24"), .(s, hid, year, wgt, defl)],
  by = c("s", "hid")
)
# Pay more than 20 times the round's median, or below a twentieth of it, is missing.
PY[, med := median(g_pay[age %between% c(10, 64)]), by = s]
PY <- PY[g_pay <= 20 * med & g_pay >= med / 20][, rp := g_pay / defl]
pay <- dcast(
  PY[
    age >= 10 & age <= 64,
    .(p = wq(rp, wgt)),
    by = .(
      year,
      g = fifelse(
        age <= 13,
        "pay1013",
        fifelse(age <= 17, "pay1417", fifelse(age >= 25, "pay2564", "pay1824"))
      )
    )
  ],
  year ~ g,
  value.var = "p"
)
V <- merge(V, pay, by = "year")
fwrite(V, file.path(EST, "value_day.csv"))
print(V)

# ------------------------------------------------------------------------------
# 4. Children's work and value of the day by main crop
# ------------------------------------------------------------------------------
nm <- c(
  "maize",
  "tobacco",
  "groundnut",
  "soya",
  "pigeonpea",
  "cotton",
  "rice",
  "beans",
  "sunflower",
  "sugarcane"
)
Y <- merge(Y, H[, .(s, hid, defl)], by = c("s", "hid"))
Y <- merge(Y, Z[, .(s, hid)], by = c("s", "hid")) # plots of the farms of the sample
Y[, yr := y / defl]
# Main crop: more than half of the plot
Y[, crop := fifelse(main %in% nm & shmain > .5, main, "mixed or other")]
Y[, kd := dkid]
Y[, wt := wgt]
Y[, vday := th * be * yr / (dad + hired + th * dkid)]
tot <- Y[, sum(wt * dkid)]
CR <- Y[,
  .(
    plots = .N,
    farms = uniqueN(hs),
    kidplots = sum(dkid > 0),
    share_kid = weighted.mean(dkid > 0, wt),
    kid_ha = sum(wt * dkid) / sum(wt * ha),
    ad_ha = sum(wt * (dad + hired)) / sum(wt * ha),
    kid_share = sum(wt * dkid) / sum(wt * (dad + hired + dkid)),
    of_all = sum(wt * dkid) / tot,
    hired_kid = weighted.mean(hkids > 0, wt),
    value_ha = wq(yr / ha, wt),
    vday = wq(vday[dkid > 0], wt[dkid > 0]),
    vday_all = wq(vday, wt)
  ),
  by = crop
][order(-of_all)]
# Plots of the same household and season compared with maize plots
D <- Y[nplots > 1]
D[, crop := relevel(factor(crop), ref = "maize")]
mk <- fepois(dkid ~ i(crop, ref = "maize") + lha | hs, D, cluster = ~ea)
ma <- fepois(I(dad + hired) ~ i(crop, ref = "maize") + lha | hs, D, cluster = ~ea)
my <- feols(
  ly ~ i(crop, ref = "maize") + lha + log(dad + hired + th * dkid + 1) | hs,
  D[y > 0],
  cluster = ~ea
)
# Model -> crop coefficients and standard errors, columns prefixed by s
g <- function(m, s) {
  data.table(
    crop = sub("crop::", "", grep("crop::", names(coef(m)), value = TRUE)),
    b = coef(m)[grep("crop::", names(coef(m)))],
    se = se(m)[grep("crop::", names(coef(m)))]
  )[, setnames(.SD, c("b", "se"), paste0(s, c("_b", "_se")))]
}
CR <- Reduce(
  function(a, b) merge(a, b, by = "crop", all.x = TRUE),
  list(CR, g(mk, "kid"), g(ma, "ad"), g(my, "out"))
)[order(-of_all)]
fwrite(CR, file.path(EST, "crops.csv"))
print(CR[, 1:13])
print(CR[, c(1, 14:19)])

# ------------------------------------------------------------------------------
# 5. Estimates by type of farm
# ------------------------------------------------------------------------------
grw <- list(
  none = quote(
    ha_tobacco +
      ha_groundnut +
      ha_soya +
      ha_pigeonpea +
      ha_cotton +
      ha_rice +
      ha_beans +
      ha_sunflower ==
      0
  ),
  any_other = quote(
    ha_tobacco +
      ha_groundnut +
      ha_soya +
      ha_pigeonpea +
      ha_cotton +
      ha_rice +
      ha_beans +
      ha_sunflower >
      0
  ),
  tobacco = quote(ha_tobacco > 0),
  groundnut = quote(ha_groundnut > 0),
  soya = quote(ha_soya > 0),
  pigeonpea = quote(ha_pigeonpea > 0),
  rice = quote(ha_rice > 0),
  cotton = quote(ha_cotton > 0),
  beans = quote(ha_beans > 0),
  small = quote(ha < .6),
  large = quote(ha >= .6),
  north_central = quote(region < 3),
  south = quote(region == 3),
  female_head = quote(hfem == 1),
  male_head = quote(hfem == 0)
)
GR <- rbindlist(lapply(names(grw), function(n) {
  x <- Z[eval(grw[[n]])]
  r <- theta_iv(x, IV0, fe = "eas")
  m <- feols(
    ly ~ I(b1 + g1 + b2 + g2) +
      am +
      af +
      b59 +
      g59 +
      k4 +
      ol +
      lha +
      I(lha^2) +
      hfem +
      hage +
      I(hage^2) +
      hg |
      eas,
    x,
    cluster = ~ea
  )
  data.table(
    group = n,
    theta = r$theta,
    lo = r$lo,
    hi = r$hi,
    beta = r$beta,
    p = r$p,
    n = r$n,
    kid = coef(m)[1],
    kidse = se(m)[1],
    man = coef(m)["am"],
    woman = coef(m)["af"],
    days = x[, weighted.mean(dkid, wgt)]
  )
}))
fwrite(GR, file.path(EST, "groups.csv"))
print(GR)

# ------------------------------------------------------------------------------
# 6. Output and poverty without children's farm work
# ------------------------------------------------------------------------------
# Rural households of the cross-sections; farm data where the household has a farm. The 2010
# households that became the panel are left out, because their harvest work is not usable.
# Output and consumption in prices of 2024.
L <- merge(
  H[
    rural == 1 & s %in% c("cs10", "cs16", "cs19", "cs24") & !(s == "cs10" & dupl == 1),
    .(s, hid, ea, year, wgt, nominal = cons, cons = cons24, size, poor, crops)
  ],
  Z[, .(s, hid, y = yr, dkid, tot = dad + hired)],
  by = c("s", "hid"),
  all.x = TRUE
)
stopifnot(!anyNA(L$cons))
# Poverty line by round in prices of its base month, recovered from the poor indicator (2010: 37,002
# kwacha, from the official report), then in prices of 2024
line <- L[
  !is.na(poor),
  .(
    line = (max((nominal / size)[poor == 1]) + min((nominal / size)[poor == 0])) / 2,
    a = max((nominal / size)[poor == 1]),
    b = min((nominal / size)[poor == 0])
  ),
  by = s
]
print(line)
line <- rbind(line[, .(s, line)], data.table(s = "cs10", line = 37002))
line <- merge(line, L[, .(k = median(cons / nominal)), by = s], by = "s")[, .(s, line = line * k)]
L <- merge(L, line, by = "s")
L[, pc := cons / size]
cat(
  "poor in 2010 at the official line of 37,002 kwacha, all households:",
  H[s == "cs10", weighted.mean(cons / size < 37002, wgt * size)],
  "\n"
)
L[, id := .I]
L[, w0 := wgt]
# theta, beta, weights -> output lost and poverty with and without the loss, by round and pooled
# (year 0)
sim <- function(t, b, w = L$w0) {
  set(L, j = "wgt", value = w)
  L[, ls := fifelse(is.na(dkid) | dkid == 0, 0, pmin(y, cons) * (1 - (tot / (tot + t * dkid))^b))]
  L[, k := !is.na(dkid) & dkid > 0]
  r <- L[,
    .(
      kid = 100 * weighted.mean(k, wgt),
      out = 100 * sum(wgt * ls) / sum((wgt * pmin(y, cons))[!is.na(y)]),
      out_kid = 100 * sum((wgt * ls)[k]) / sum((wgt * pmin(y, cons))[k]),
      cons_kid = 100 * sum((wgt * ls)[k]) / sum((wgt * cons)[k]),
      pov0 = 100 * weighted.mean(pc < line, wgt * size),
      pov1 = 100 * weighted.mean((cons - ls) / size < line, wgt * size),
      pov0k = 100 * weighted.mean((pc < line)[k], (wgt * size)[k]),
      pov1k = 100 * weighted.mean(((cons - ls) / size < line)[k], (wgt * size)[k])
    ),
    by = year
  ]
  rbind(
    r,
    L[, .(
      year = 0L,
      kid = 100 * weighted.mean(k, wgt),
      out = 100 * sum(wgt * ls) / sum((wgt * pmin(y, cons))[!is.na(y)]),
      out_kid = 100 * sum((wgt * ls)[k]) / sum((wgt * pmin(y, cons))[k]),
      cons_kid = 100 * sum((wgt * ls)[k]) / sum((wgt * cons)[k]),
      pov0 = NA,
      pov1 = NA,
      pov0k = NA,
      pov1k = NA
    )],
    fill = TRUE
  )[order(year)]
}
# Point estimate, bootstrap intervals and the case theta = 0.15
S <- sim(th, be)
S[, `:=`(dpov = pov1 - pov0, dpovk = pov1k - pov0k)]
k <- match(L$ea, rownames(bw))
bs <- rbindlist(lapply(seq_len(nrow(B)), function(i) {
  # areas without a farm in the estimation keep their weight
  sim(B$th[i], B$be[i], L$w0 * fcoalesce(as.numeric(bw[k, i]), 1))[, i := i]
}))
ci <- bs[,
  .(
    out_lo = q2(out)[1],
    out_hi = q2(out)[2],
    outk_lo = q2(out_kid)[1],
    outk_hi = q2(out_kid)[2],
    consk_lo = q2(cons_kid)[1],
    consk_hi = q2(cons_kid)[2],
    dpov_lo = q2(pov1 - pov0)[1],
    dpov_hi = q2(pov1 - pov0)[2],
    dpovk_lo = q2(pov1k - pov0k)[1],
    dpovk_hi = q2(pov1k - pov0k)[2]
  ),
  by = year
]
S <- merge(S, ci, by = "year")
r15 <- sim(.15, be)[, .(year, out_rep = out, outk_rep = out_kid)]
S <- merge(S, r15, by = "year")
fwrite(S, file.path(EST, "without.csv"))
print(S)
