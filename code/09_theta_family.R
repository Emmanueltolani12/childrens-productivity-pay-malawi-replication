# 09_theta_family.R -- Theta on farms where all children aged 10-17 are the head's own or with own children as
#   instruments, and the value of the day read from the output of one more child.
# Input:  farms.rds, persons.rds, members_pooled.csv
# Output: theta_family.csv, theta_own.csv (Table 4)

# ------------------------------------------------------------------------------
# 1. Setup and data
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
setFixest_nthreads(3)
Z <- readRDS(file.path(CLEAN, "farms.rds"))
P <- readRDS(file.path(CLEAN, "persons.rds"))
# Name of the relation-to-head variable and its values by round
print(intersect(c("rel", "relation", "relhead", "mumhere", "dadhere"), names(P)))
r <- intersect(c("rel", "relation", "relhead"), names(P))[1]
print(P[age %between% c(10, 17), .N, keyby = c("s", r)][, dcast(
  .SD,
  as.formula(paste(r, "~ s")),
  value.var = "N"
)])

# ------------------------------------------------------------------------------
# 2. Own children only, and value of the day from one more child
# ------------------------------------------------------------------------------
# A child of the head is coded so and has a parent in the household: in 2010 many grandchildren are
# coded as children.
P[, ow := get(r) %in% 3 & (mumhere %in% 1 | dadhere %in% 1)]
F <- P[age %between% c(10, 17), .(own = all(ow)), by = .(s, hid)]
Z <- merge(Z, F, by = c("s", "hid"), all.x = TRUE)
Z[is.na(own), own := TRUE]
a <- theta_iv(Z[own == TRUE], IV0)
k <- Z[dkid > 0]
M <- fread(file.path(EST, "members_pooled.csv"))[effects == "eas"]
g <- function(o, m) M[outcome == o & member == m, b]
o <- data.table(
  theta = a$theta,
  lo = a$lo,
  hi = a$hi,
  beta = a$beta,
  p = a$p,
  n = a$n,
  other = Z[b1 + g1 + b2 + g2 > 0, 100 * mean(!own)],
  med_out = wq(k$yr, k$wgt),
  day1013 = g("ly", "k1013") * wq(k$yr, k$wgt) / g("dkid", "k1013"),
  day1417 = g("ly", "k1417") * wq(k$yr, k$wgt) / g("dkid", "k1417")
)
fwrite(o, file.path(EST, "theta_family.csv"))
print(o)

# ------------------------------------------------------------------------------
# 3. Own children as instruments, with and without adult schooling
# ------------------------------------------------------------------------------
# Number of other children is held constant when own children are the instruments
N <- P[
  age %between% c(10, 17),
  .(
    ob1 = sum(age <= 13 & female == 0 & ow),
    og1 = sum(age <= 13 & female == 1 & ow),
    ob2 = sum(age >= 14 & female == 0 & ow),
    og2 = sum(age >= 14 & female == 1 & ow),
    oth = sum(!ow)
  ),
  by = .(s, hid)
]
Z <- merge(Z, N, by = c("s", "hid"), all.x = TRUE)
for (v in c("ob1", "og1", "ob2", "og2", "oth")) {
  set(Z, which(is.na(Z[[v]])), v, 0)
}
Z <- merge(
  Z,
  P[age >= 18 & !is.na(grade), .(admean = mean(grade)), by = .(s, hid)],
  by = c("s", "hid"),
  all.x = TRUE
)
Z[is.na(admean), admean := -1]
# Farms, GMM result -> median value of a day and its range over the joint 95% region
V <- function(d, r) {
  i <- d[dkid > 0]
  v <- function(b, t) wq(t * b * i$yr / (i$dad + i$hired + t * i$dkid), i$wgt)
  c(v(r$beta, r$theta), range(over(r$reg, v)))
}
# Label, farms, instruments, controls -> one row
one <- function(l, d, inst, ctrl) {
  r <- theta_iv(d, inst, ctrl)
  w <- V(d, r)
  data.table(
    spec = l,
    theta = r$theta,
    lo = r$lo,
    hi = r$hi,
    beta = r$beta,
    p = r$p,
    n = r$n,
    day = w[1],
    day_lo = w[2],
    day_hi = w[3]
  )
}
own <- c("ob1", "og1", "ob2", "og2", "am", "af")
sc <- paste(CTRL, "+ admean")
R <- rbind(
  one("all", Z, IV0, CTRL),
  one("own only", Z[oth == 0], IV0, CTRL),
  one("own only, schooling", Z[oth == 0], IV0, sc),
  one("own as instruments", Z, own, paste(CTRL, "+ oth")),
  one("own as instruments, schooling", Z, own, paste(sc, "+ oth")),
  one("parents present: head under 60", Z[hage < 60], IV0, CTRL),
  one("head under 60, schooling", Z[hage < 60], IV0, sc)
)
fwrite(R, file.path(EST, "theta_own.csv"))
print(R)
