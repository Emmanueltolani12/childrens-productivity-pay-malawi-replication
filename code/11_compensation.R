# 11_compensation.R -- How much a household would have to receive so that its income does not fall when its children
#   stop working on the farm, who needs how much, what share of families a given payment covers and what it costs, and
#   the price of replacing children by hired adults.
# Input:  farms.rds, persons.rds, households.rds, children.rds, price_index.csv, value_day.csv
# Output: need.csv (need by group), need_age.csv (need per child by age),
#         cover.csv (families covered by each payment), cost.csv (cost in 2024),
#         payment.csv (coverage and cost of three payments per child),
#         replace.csv (cost of hired adults, 2024), bonus.csv (school bonus of the transfer),
#         understated.csv (estimates if children worked twice the reported days),
#         attend.csv (school attendance of children who work on the farm),
#         prices.csv (harvests in prices of the harvest months),
#         today.csv (payment and budget in prices of October 2026)

# ------------------------------------------------------------------------------
# 1. Data and the two estimates (Table 6: baseline, fertiliser held constant)
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
SCT <- 16380 * 12 # mean transfer to a household in a year, UNICEF Malawi budget brief 2025/26
# Budget of the regular cash transfer programme in 2024/25, MWK billion, same source, Table 3: government 4.159,
# Germany 29.889, multi-donor trust fund 52.568. Urban support and emergency transfers are left out.
BUDGET <- 86.616
Z <- readRDS(file.path(CLEAN, "farms.rds"))
P <- readRDS(file.path(CLEAN, "persons.rds"))
H <- readRDS(file.path(CLEAN, "households.rds"))
C <- readRDS(file.path(CLEAN, "children.rds"))
E <- list(
  base = theta_iv(Z, IV0, CTRL, fe = "eas"),
  fert = theta_iv(Z, IV0, paste(CTRL, "+ lf + nof"), fe = "eas")
)
for (e in names(E)) {
  cat(e, "theta", E[[e]]$theta, "beta", E[[e]]$beta, "\n")
}
# Farms on which children work. Need: output lost without children's days, output capped at total
# consumption as in Table 6.
K <- Z[dkid > 0 & !is.na(cons24)]
K[, A := dad + hired]
need <- function(b, t, d = K) pmin(d$yr, d$cons24) * (1 - (d$A / (d$A + t * d$dkid))^b)
K[, base := need(E$base$beta, E$base$theta)]
K[, fert := need(E$fert$beta, E$fert$theta)]
K[, `:=`(n1 = b1 + g1, n2 = b2 + g2)]
K[, nk := n1 + n2]

# ------------------------------------------------------------------------------
# 2. Need by type of household
# ------------------------------------------------------------------------------
# Thirds of consumption per person and of cropped area within each round
third <- function(x, w) {
  1 + (x > wq(x, w, 1 / 3)) + (x > wq(x, w, 2 / 3))
}
K[, `:=`(ct = third(cons24 / size, wgt), at = third(ha, wgt)), by = s]
# Group -> mean need with 95% range, spread over households, share of consumption
grp <- function(n, d) {
  r <- lapply(names(E), function(e) {
    x <- d[[e]]
    q <- range(over(E[[e]]$reg, function(b, t) weighted.mean(need(b, t, d), d$wgt)))
    o <- data.table(
      mean = weighted.mean(x, d$wgt),
      lo = q[1],
      hi = q[2],
      p25 = wq(x, d$wgt, .25),
      p50 = wq(x, d$wgt),
      p75 = wq(x, d$wgt, .75),
      p90 = wq(x, d$wgt, .9),
      cons = 100 * sum(x * d$wgt) / sum(d$cons24 * d$wgt),
      below_sct = 100 * weighted.mean(x < SCT, d$wgt)
    )
    setnames(o, paste0(e, "_", names(o)))
  })
  cbind(data.table(group = n, farms = nrow(d), days = weighted.mean(d$dkid, d$wgt)), do.call(cbind, r))
}
G <- rbind(
  grp("all", K),
  grp("round 2024", K[year == 2024]),
  grp("one child", K[nk == 1]),
  grp("two children", K[nk == 2]),
  grp("three or more", K[nk >= 3]),
  grp("land, lowest third", K[at == 1]),
  grp("land, middle third", K[at == 2]),
  grp("land, highest third", K[at == 3]),
  grp("consumption, lowest third", K[ct == 1]),
  grp("consumption, middle third", K[ct == 2]),
  grp("consumption, highest third", K[ct == 3])
)
fwrite(G, file.path(EST, "need.csv"))
print(G[, .(group, farms, days, base_mean, base_lo, base_hi, base_p50, base_p75, base_p90, base_cons, base_below_sct, fert_mean, fert_p50, fert_p75)])

# ------------------------------------------------------------------------------
# 3. Need for each working child by age (a household's need divided by the days of each child)
# ------------------------------------------------------------------------------
W <- merge(
  P[age %between% c(5, 17) & sdays > 0, .(s, hid, age, female, sdays)],
  K[, .(s, hid, wgt, dkid, base, fert)],
  by = c("s", "hid")
)
W[, g := fifelse(age <= 9, "5-9", fifelse(age <= 13, "10-13", "14-17"))]
W[, sh := sdays / pmax(dkid, sum(sdays)), by = .(s, hid)] # shares add up to at most one
A <- W[,
  .(
    children = .N,
    days = weighted.mean(sdays, wgt),
    base = weighted.mean(base * sh, wgt),
    base_p50 = wq(base * sh, wgt),
    base_p75 = wq(base * sh, wgt, .75),
    fert = weighted.mean(fert * sh, wgt),
    fert_p50 = wq(fert * sh, wgt),
    of_need = sum(wgt * base * sh)
  ),
  by = g
][order(-g)]
A[, of_need := 100 * of_need / sum(of_need)]
fwrite(A, file.path(EST, "need_age.csv"))
print(A)

# ------------------------------------------------------------------------------
# 4. Families covered by a payment for each child aged 10-17
# ------------------------------------------------------------------------------
# Farms where children work and at least one member is aged 10-17
D <- K[nk > 0]
cat("farms with a child aged 10-17 among those using children's work:", nrow(D) / nrow(K), "\n")
pay <- seq(0, 100000, 1000)
V <- rbindlist(lapply(names(E), function(e) {
  x <- D[[e]]
  data.table(
    estimate = e,
    pay = pay,
    child = sapply(pay, function(p) 100 * weighted.mean(x <= p * D$nk, D$wgt)),
    household = sapply(pay, function(p) 100 * weighted.mean(x <= p, D$wgt)),
    loss = sapply(pay, function(p) 100 * sum(D$wgt * pmin(x, p * D$nk)) / sum(D$wgt * x))
  )
}))
fwrite(V, file.path(EST, "cover.csv"))
# Payment per child that covers 50, 75 and 90 percent of these families
QN <- sapply(names(E), function(e) sapply(c(.5, .75, .9), function(q) wq(D[[e]] / D$nk, D$wgt, q)))
rownames(QN) <- c("p50", "p75", "p90")
print(QN)
fwrite(as.data.table(QN, keep.rownames = "q"), file.path(EST, "cover_q.csv"))

# ------------------------------------------------------------------------------
# 5. Cost for the country, rural households of 2024
# ------------------------------------------------------------------------------
B <- merge(
  H[s == "cs24" & rural == 1, .(s, hid, wgt, poor, crops)],
  Z[s == "cs24", .(s, hid, dkid, dad, hired, yr, cons24)],
  by = c("s", "hid"),
  all.x = TRUE
)
k <- C[s == "cs24" & rural == 1 & age %between% c(10, 17), .(nk = .N, n1 = sum(age <= 13), worked = sum(sdays > 0, na.rm = TRUE)), by = .(s, hid)]
B <- merge(B, k, by = c("s", "hid"), all.x = TRUE)
# Farms are all households that grow crops; needs are summed over farms with a recorded harvest
B[, `:=`(nk = na0(nk), farm = crops == 1, A = dad + hired)]
for (e in names(E)) {
  B[, (e) := fifelse(!is.na(yr) & dkid > 0, need(E[[e]]$beta, E[[e]]$theta, B), 0)]
}
cost <- function(n, d, p) {
  data.table(
    group = n,
    households = sum(d$wgt) / 1000,
    children = sum(d$wgt * d$nk) / 1000,
    payment = p,
    bn = sum(d$wgt * d$nk) * p / 1e9,
    budget = 100 * sum(d$wgt * d$nk) * p / 1e9 / BUDGET,
    worked = 100 * sum(d$wgt * (na0(d$worked) == 0) * d$nk) / sum(d$wgt * d$nk)
  )
}
PAY <- c(10000, 25000, 50000) # payments per child aged 10-17 and season
TY <- rbindlist(lapply(PAY, function(p) {
  data.table(
    pay = p,
    base = 100 * weighted.mean(D$base <= p * D$nk, D$wgt),
    fert = 100 * weighted.mean(D$fert <= p * D$nk, D$wgt),
    small = D[at == 1, 100 * weighted.mean(base <= p * nk, wgt)],
    large = D[at == 3, 100 * weighted.mean(base <= p * nk, wgt)],
    loss = 100 * sum(D$wgt * pmin(D$base, p * D$nk)) / sum(D$wgt * D$base),
    lo = min(over(E$base$reg, function(b, t) 100 * weighted.mean(need(b, t, D) <= p * D$nk, D$wgt))),
    hi = max(over(E$base$reg, function(b, t) 100 * weighted.mean(need(b, t, D) <= p * D$nk, D$wgt))),
    bn_poor = cost("", B[farm & nk > 0 & poor == 1], p)$bn,
    budget_poor = cost("", B[farm & nk > 0 & poor == 1], p)$budget,
    bn_all = cost("", B[farm & nk > 0], p)$bn,
    budget_all = cost("", B[farm & nk > 0], p)$budget
  )
}))
fwrite(TY, file.path(EST, "payment.csv"))
print(TY)
p2 <- PAY[2]
O <- rbind(
  cost("farms with a child aged 10-17", B[farm & nk > 0], p2),
  cost("poor farms with a child aged 10-17", B[farm & nk > 0 & poor == 1], p2),
  cost("poor farms, children who worked", B[farm & nk > 0 & poor == 1][, nk := worked][], p2),
  cost("poor farms with a child aged 10-13", B[farm & poor == 1][, nk := na0(n1)][nk > 0], p2)
)
# Exact compensation of every family: sum of all needs, with the range of the estimate
rg <- range(over(E$base$reg, function(b, t) B[!is.na(yr) & dkid > 0, sum(wgt * need(b, t, .SD))] / 1e9))
O <- rbind(
  O,
  data.table(
    group = c("sum of needs, baseline", "sum of needs, fertiliser", "lowest", "highest"),
    households = B[!is.na(yr) & dkid > 0, sum(wgt)] / 1000,
    bn = c(B[, sum(wgt * base)], B[, sum(wgt * fert)], rg * 1e9) / 1e9
  )[, budget := 100 * bn / BUDGET],
  fill = TRUE
)
fwrite(O, file.path(EST, "cost.csv"))
print(O)

# School bonus of the transfer for a child of primary age, MWK 9,600 in the school year 2018/19
# (Otchere et al. 2020), in prices of 2024 with the index of the interviews of April to July 2019
BO <- H[s == "cs19" & iy == 2019 & im <= 7, .(bonus19 = 9600, bonus24 = 9600 / mean(defl))]
fwrite(BO, file.path(EST, "bonus.csv"))
print(BO)

# ------------------------------------------------------------------------------
# 6. Children's days understated by half
# ------------------------------------------------------------------------------
# The need depends on theta times the days of children. If all reports are too low by the same factor,
# theta falls by this factor and the need stays the same, while the value of a true day falls.
U <- rbindlist(lapply(1:2, function(m) {
  d <- copy(Z)[, dkid := m * dkid]
  e <- theta_iv(d, IV0, CTRL, fe = "eas")
  x <- d[dkid > 0 & !is.na(cons24)]
  x[, A := dad + hired]
  data.table(
    factor = m,
    theta = e$theta,
    beta = e$beta,
    day = d[dkid > 0, wq(e$theta * e$beta * yr / (dad + hired + e$theta * dkid), wgt)],
    need = weighted.mean(need(e$beta, e$theta, x), x$wgt)
  )
}))
fwrite(U, file.path(EST, "understated.csv"))
print(U)
# Share of the children who worked in the season that are reported to attend school, 2016 to 2024
x <- merge(
  C[rural == 1 & age %between% c(10, 17) & sdays > 0 & !is.na(attend) & s %in% c("cs16", "cs19", "cs24"), .(s, hid, age, attend)],
  H[, .(s, hid, wgt)],
  by = c("s", "hid")
)
AT <- x[, .(
  all = 100 * weighted.mean(attend, wgt),
  young = 100 * weighted.mean(attend[age <= 13], wgt[age <= 13]),
  old = 100 * weighted.mean(attend[age >= 14], wgt[age >= 14]),
  n = .N
)]
fwrite(AT, file.path(EST, "attend.csv"))
print(AT)

# ------------------------------------------------------------------------------
# 7. Replacing children by hired adults, 2024
# ------------------------------------------------------------------------------
Y <- fread(file.path(EST, "value_day.csv"))[year == 2024]
J <- K[year == 2024]
t0 <- E$base$theta
w <- Y$pay2564
X <- data.table(
  pay = w,
  adult_value = Y$adult,
  days = J[, weighted.mean(dkid, wgt)],
  adult_days = t0 * J[, weighted.mean(dkid, wgt)],
  hire = t0 * w * J[, weighted.mean(dkid, wgt)],
  need = J[, weighted.mean(base, wgt)],
  hire_p50 = t0 * w * J[, wq(dkid, wgt)],
  need_p50 = J[, wq(base, wgt)],
  subsidy = 100 * (1 - Y$adult / w)
)
# with the smallest and largest accepted ratio of a child's to an adult's day
X[, `:=`(hire_lo = E$base$lo * w * days, hire_hi = E$base$hi * w * days)]
fwrite(X, file.path(EST, "replace.csv"))
print(X)

# ------------------------------------------------------------------------------
# 8. Inflation
# ------------------------------------------------------------------------------
# Harvests in the mean prices of May to August of the harvest year instead of the interview month.
# The index starts in 2010; farms with a harvest of 2009 keep the interview month. Theta and beta do
# not change, because output enters the estimates before it is put in constant prices.
P <- fread(file.path(CLEAN, "price_index.csv"))
base24 <- H[year == 2024 & s == "cs24", mean(cpi)] # interviews of 2024/25, the base of all values
V <- H[, .(s, hid, interview = defl, hy = fifelse(im >= 5, iy, iy - 1))]
V <- merge(V, P[m %in% 5:8, .(harvest = mean(cpi) / base24), by = .(hy = year)], by = "hy", all.x = TRUE)
V <- merge(K, V, by = c("s", "hid"))
V[is.na(harvest), harvest := interview]
one <- function(n, d) {
  x <- copy(V)[, yr := yr * interview / d]
  x[, `:=`(n0 = need(E$base$beta, E$base$theta, x), day = E$base$theta * E$base$beta * yr / (A + E$base$theta * dkid))]
  data.table(
    prices = n,
    day = wq(x$day, x$wgt),
    need = weighted.mean(x$n0, x$wgt),
    covered = 100 * x[nk > 0, weighted.mean(n0 <= p2 * nk, wgt)]
  )
}
X <- rbind(one("interview month", V$interview), one("harvest months", V$harvest))
fwrite(X, file.path(EST, "prices.csv"))
print(X)
# The payment in prices of October 2026, and its cost next to the budget of 2026/27 (MWK 96 billion,
# UNICEF Malawi budget brief 2026/27). Budget years run from April to March, with October in the middle.
z <- P[month == "2026-10"]
f <- z$cpi / base24
bn <- function(g) O[group == g, bn]
X <- data.table(
  rise = 100 * (f - 1),
  inflation = z$inflation,
  loss = 100 * (1 - 1 / (1 + z$inflation / 100)),
  pay = p2 * f,
  budget_real = 100 * ((96 / z$cpi) / (BUDGET / P[month == "2024-10", cpi]) - 1),
  share_all = 100 * bn("poor farms with a child aged 10-17") * f / 96,
  share_young = 100 * bn("poor farms with a child aged 10-13") * f / 96
)
fwrite(X, file.path(EST, "today.csv"))
print(X)
