# 15_labour_market.R -- Family members and labour demand on the farm (test of separation), and the value of a day on
#   the farm against local pay for families that sell labour, hire it, do both or neither.
# Input:  farms.rds, persons.rds, households.rds, theta_main.rds
# Output: separation.csv (Table 3), position.csv and position_own.csv (Table 7), own_pay.csv (Section 5),
#         casual_work.csv (Table 2)

# ------------------------------------------------------------------------------
# 1. Setup and data
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
setFixest_nthreads(2)
Z <- readRDS(file.path(CLEAN, "farms.rds"))
H <- readRDS(file.path(CLEAN, "households.rds"))
P <- readRDS(file.path(CLEAN, "persons.rds"))
m0 <- readRDS(file.path(FIT, "theta_main.rds"))
Z[, `:=`(k59 = b59 + g59, k1013 = b1 + g1, k1417 = b2 + g2, a1864 = am + af)]
Z[, `:=`(family = dad + dkid, total = dad + dkid + hired, any = 100 * (hired > 0))]
Z[, `:=`(ltotal = log(total))]

# ------------------------------------------------------------------------------
# 2. Does the family determine how much labour the farm uses?
# ------------------------------------------------------------------------------
# With complete labour markets, days of work on the farm depend on land and prices and not on the family.
cm <- c("k4", "k59", "k1013", "k1417", "a1864", "ol")
ct <- "lha + I(lha^2) + hfem + hage + I(hage^2) + hg"
S <- rbindlist(lapply(c("family", "hired", "total", "ltotal", "any"), function(v) {
  rbindlist(lapply(c("eas", "line"), function(e) {
    x <- if (e == "line") Z[substr(s, 1, 2) == "ph"] else Z
    m <- feols(
      as.formula(paste(v, "~", paste(cm, collapse = "+"), "+", ct, if (e == "line") "| line + s" else "| eas")),
      x,
      cluster = ~ea
    )
    w <- wald(m, cm, print = FALSE)
    data.table(outcome = v, effects = e, member = cm, b = coef(m)[cm], se = se(m)[cm], f = w$stat, pf = w$p, n = nobs(m))
  }))
}))
fwrite(S, file.path(EST, "separation.csv"))
print(dcast(S, effects + member ~ outcome, value.var = "b"), digits = 3)
print(unique(S[, .(outcome, effects, f, pf, n)]), digits = 3)

# ------------------------------------------------------------------------------
# 3. Position of the family in the labour market
# ------------------------------------------------------------------------------
G <- merge(
  P[, .(s, hid, id, age, y_gan, gan_days, g_pay, sdays)],
  H[, .(s, hid, eas, rural, defl)],
  by = c("s", "hid")
)
G[, med := median(g_pay[g_pay > 0 & age %between% c(10, 64)], na.rm = TRUE), by = s]
G[g_pay > 20 * med | g_pay < med / 20 | g_pay <= 0, g_pay := NA_real_]
G[, rp := g_pay / defl]
# Casual work of adults and children of the household in the last twelve months
hh <- G[, .(
  sell = any(y_gan == 1 & age >= 18, na.rm = TRUE),
  sellk = any(y_gan == 1 & age %between% c(10, 17), na.rm = TRUE),
  cdays = sum(gan_days[age >= 18], na.rm = TRUE)
), by = .(s, hid)]
# Local pay of adults: median of the enumeration area and round
lp <- G[rural == 1 & y_gan == 1 & !is.na(rp) & age %between% c(18, 64), .(pay = median(rp), workers = .N), by = eas]
Z <- merge(merge(Z, hh, by = c("s", "hid")), lp, by = "eas", all.x = TRUE)
cat("farms in areas without a report of adult casual pay:", Z[, sum(is.na(pay))], "of", nrow(Z), "\n")
Z <- Z[!is.na(pay)]
Z[, type := fcase(
  sell & hired == 0, "sells", sell & hired > 0, "sells and hires", !sell & hired > 0, "hires", default = "neither"
)]
# Value of an adult's day at the margin for (beta, theta), and average output per day of adult work
mv <- function(d, b, t) b * d$yr / (d$dad + d$hired + t * d$dkid)
row <- function(d, l) {
  v <- mv(d, m0$beta, m0$theta)
  a <- mv(d, 1, m0$theta)
  e <- over(m0$reg, function(b, t) wq(mv(d, b, t) / d$pay, d$wgt))
  data.table(
    group = l, farms = nrow(d), share = NA_real_, value = wq(v, d$wgt), pay = wq(d$pay, d$wgt),
    ratio = wq(v / d$pay, d$wgt), lo = min(e), hi = max(e),
    average = wq(a / d$pay, d$wgt), below = 100 * weighted.mean(a < d$pay, d$wgt),
    adults = weighted.mean(d$dad, d$wgt), casual = weighted.mean(d$cdays, d$wgt), ha = weighted.mean(d$ha, d$wgt)
  )
}
o <- c("sells", "sells and hires", "neither", "hires")
Q <- rbind(row(Z, "all"), rbindlist(lapply(o, function(k) row(Z[type == k], k))))
Q[, share := 100 * c(1, sapply(o, function(k) Z[, sum(wgt * (type == k)) / sum(wgt)]))]
# The same comparison with the elasticity of output estimated for each group
OW <- rbindlist(lapply(c("all", "sell", "no sale"), function(k) {
  d <- if (k == "all") Z else Z[sell == (k == "sell")]
  r <- theta_iv(d, IV0)
  data.table(
    group = k, theta = r$theta, tlo = r$lo, thi = r$hi, beta = r$beta, blo = r$blo, bhi = r$bhi, p = r$p, n = r$n,
    ratio = wq(mv(d, r$beta, r$theta) / d$pay, d$wgt)
  )
}))
fwrite(Q, file.path(EST, "position.csv"))
fwrite(OW, file.path(EST, "position_own.csv"))
print(Q, digits = 3)
print(OW, digits = 3)

# ------------------------------------------------------------------------------
# 4. Children who work on the family farm and for pay: farm value and own pay
# ------------------------------------------------------------------------------
K <- merge(
  G[age %between% c(10, 17) & y_gan == 1 & !is.na(rp) & sdays > 0, .(s, hid, id, age, rp, sdays, gan_days)],
  Z[, .(s, hid, ea, wgt, yr, dad, hired, dkid)],
  by = c("s", "hid")
)
own <- function(d, l) {
  h <- function(b, t) wq(t * mv(d, b, t) / d$rp, d$wgt)
  e <- over(m0$reg, h)
  data.table(
    group = l, children = nrow(d), value = wq(m0$theta * mv(d, m0$beta, m0$theta), d$wgt), pay = wq(d$rp, d$wgt),
    ratio = h(m0$beta, m0$theta), lo = min(e), hi = max(e),
    below = 100 * weighted.mean(m0$theta * mv(d, m0$beta, m0$theta) < d$rp, d$wgt),
    farm = weighted.mean(d$sdays, d$wgt), casual = weighted.mean(d$gan_days, d$wgt, na.rm = TRUE)
  )
}
OP <- rbind(own(K[age <= 13], "10-13"), own(K[age >= 14], "14-17"))
fwrite(OP, file.path(EST, "own_pay.csv"))
print(OP, digits = 3)

# ------------------------------------------------------------------------------
# 5. Casual work of children and adults (Table 2)
# ------------------------------------------------------------------------------
X <- merge(
  P[age %between% c(10, 64)],
  H[dupl == 0 & rural == 1, .(s, hid, wgt, defl)],
  by = c("s", "hid")
)
X[, g := fcase(age <= 13, "10-13", age <= 17, "14-17", female == 0, "men", default = "women")]
X[, med := median(g_pay[g_pay > 0], na.rm = TRUE), by = s]
X[g_pay > 20 * med | g_pay < med / 20 | g_pay <= 0, g_pay := NA_real_]
CW <- X[, .(
  persons = .N,
  casual = 100 * weighted.mean(y_gan == 1, wgt, na.rm = TRUE),
  days = weighted.mean(gan_days[which(y_gan == 1)], wgt[which(y_gan == 1)], na.rm = TRUE),
  pay = wq((g_pay / defl)[which(y_gan == 1)], wgt[which(y_gan == 1)]),
  hours = {
    k <- which(y_gan == 1 & h_gan > 0 & g_day > 0)
    weighted.mean(pmin(h_gan[k] / g_day[k], 16), wgt[k])
  },
  farm = 100 * weighted.mean(sdays[which(y_gan == 1)] > 0, wgt[which(y_gan == 1)], na.rm = TRUE),
  farm_only = 100 * weighted.mean(sdays > 0 & y_gan %in% 0, wgt, na.rm = TRUE)
), keyby = g]
fwrite(CW, file.path(EST, "casual_work.csv"))
print(CW, digits = 3)
