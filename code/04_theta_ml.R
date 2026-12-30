# 04_theta_ml.R -- The same moments after boosted trees remove the controls (cross-fitted by enumeration area), and
#   heterogeneity by causal forest. Runs its parts theta, theta_inputs and forest in turn, or only the one named as argument.
# Input:  farms.rds, plots_est.rds, persons.rds
# Output: theta_ml.csv, theta_inputs_ml.csv (Table 4), *_ml_profile.csv (Figure 3A),
#         forest.csv (Table A11)

# ------------------------------------------------------------------------------
# 1. Setup and data
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_theta.R")
suppressMessages({
  library(xgboost)
  library(grf)
})
part <- commandArgs(TRUE)[1]
if (is.na(part)) { # no argument: the three parts one after the other
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  for (part in c("theta", "theta_inputs", "forest")) {
    if (system2(rscript, c("code/04_theta_ml.R", part)) != 0) stop(part, " failed")
  }
  quit(save = "no")
}
Z <- readRDS(file.path(CLEAN, "farms.rds"))
Y <- readRDS(file.path(CLEAN, "plots_est.rds"))
# Soil, manure and pesticide by farm, area-weighted over plots
S <- Y[,
  .(
    good = weighted.mean(soilq == 1, ha),
    poor_ = weighted.mean(soilq == 3, ha),
    sand = weighted.mean(soil == 1, ha),
    clay = weighted.mean(soil == 3, ha),
    orgs = weighted.mean(org, ha),
    pests = weighted.mean(pest, ha)
  ),
  by = .(s, hid)
]
Z <- merge(Z, S, by = c("s", "hid"))
grp <- grep("^ha_", names(Z), value = TRUE)
# Crop area shares
for (v in grp) {
  set(Z, j = sub("ha_", "sh_", v), value = Z[[v]] / Z$ha)
}
# Mean schooling of adults
P <- readRDS(file.path(CLEAN, "persons.rds"))
AM <- P[age >= 18 & !is.na(grade), .(admean = mean(grade)), by = .(s, hid)]
Z <- merge(Z, AM, by = c("s", "hid"), all.x = TRUE)
# Missing values coded as -1 (schooling, fertiliser) or 0 (rainfall)
Z[is.na(lf), `:=`(lf = -1, nof = 0)]
Z[is.na(admean), admean := -1] # the mean, because the highest schooling among adults rises with their number
Z[is.na(hgrade), hgrade := -1]
Z[is.na(z0), z0 := 0]
for (q in 1:3) {
  Z <- Z[, if (.N > 1) .SD, by = eas]
}

# ------------------------------------------------------------------------------
# 2. Features for the trees
# ------------------------------------------------------------------------------
xa <- c(
  "lha",
  "hfem",
  "hage",
  "hgrade",
  "admean",
  "k4",
  "ol",
  "meas",
  "good",
  "poor_",
  "sand",
  "clay"
)
xb <- c(xa, "np", "orgs", "pests", "lf", "nof", grep("^sh_", names(Z), value = TRUE))
xv <- if (part == "theta_inputs") xb else xa
# Levels and deviations from the area by round mean, plus timing, region, rainfall
XX <- as.matrix(Z[, ..xv])
Xd <- fixest::demean(XX, list(Z$eas), nthreads = 4)
colnames(Xd) <- paste0("d_", xv)
FX <- cbind(XX, Xd, year = Z$year, im = Z$im, region = Z$region, z0 = Z$z0)

# ------------------------------------------------------------------------------
# 3. GMM after boosted trees remove the controls
# ------------------------------------------------------------------------------
if (part %in% c("theta", "theta_inputs")) {
  # five folds of enumeration areas, drawn anew in each of five repetitions
  reps <- 5
  set.seed(1)
  ea <- unique(Z$ea)
  folds <- sapply(1:reps, function(r) {
    sample(rep(1:5, length.out = length(ea)))[match(Z$ea, ea)]
  })
  # coarse grid of theta for the trees, fine grid for the estimate
  cg <- c(-.2, 0, .1, .2, .35, .5, .65, .8, 1, 1.3, 1.7, 2.1, 2.5, 3.5, 5, 8)
  fine <- GRID
  T0 <- cbind(
    ly = Z$ly,
    as.matrix(Z[, ..IV0]),
    sapply(cg, function(t) log(pmax(Z$dad + Z$hired + t * Z$dkid, .5)))
  )
  Td <- fixest::demean(T0, list(Z$eas), nthreads = 4)
  # cross-fitted residuals of output, instruments and log labour
  cl <- parallel::makeCluster(5)
  parallel::clusterExport(cl, c("FX", "Td", "folds", "reps"))
  invisible(parallel::clusterEvalQ(cl, library(xgboost)))
  Rs <- parallel::parSapply(cl, seq_len(ncol(Td)), function(j) {
    hat <- matrix(0, nrow(Td), reps)
    for (r in 1:reps) {
      for (k in 1:5) {
        tr <- folds[, r] != k
        # the same seed for every column, which keeps the profile over theta smooth
        set.seed(10 * r + k)
        m <- xgb.train(
          list(
            max_depth = 5,
            eta = .08,
            min_child_weight = 50,
            subsample = .7,
            colsample_bytree = .6,
            lambda = 5,
            nthread = 1
          ),
          xgb.DMatrix(FX[tr, ], label = Td[tr, j]),
          nrounds = 120
        )
        hat[!tr, r] <- predict(m, xgb.DMatrix(FX[!tr, ]))
      }
    }
    # residual from the mean prediction of the repetitions
    Td[, j] - rowMeans(hat)
  })
  parallel::stopCluster(cl)
  # interpolate log labour to the fine grid and estimate
  cat("share of variance removed", round(1 - apply(Rs, 2, var) / apply(Td, 2, var), 3), "\n")
  ni <- length(IV0)
  Lc <- Rs[, -(1:(1 + ni))]
  # linear in log labour between the values of the coarse grid
  Lf <- t(apply(Lc, 1, function(v) approx(cg, v, fine)$y))
  r <- theta_core(Rs[, 1], Rs[, 2:(1 + ni)], Lf, as.integer(factor(Z$ea)), fine, 0)
  o <- data.table(
    spec = if (part == "theta") "boosted trees" else "boosted trees, inputs and crops",
    theta = r$theta,
    lo = r$lo,
    hi = r$hi,
    beta = r$beta,
    J = r$J,
    df = r$df,
    p = r$p,
    n = r$n
  )
  print(o)
  fwrite(o, file.path(EST, paste0("", part, "_ml.csv")))
  fwrite(r$prof, file.path(EST, paste0("", part, "_ml_profile.csv")))
  fwrite(r$reg, file.path(EST, paste0("", part, "_ml_region.csv")))
}

# ------------------------------------------------------------------------------
# 4. Causal forest: effect of one more child by type of farm
# ------------------------------------------------------------------------------
if (part == "forest") {
  # what one more child aged 10-17 adds to output, by farm type; both sides net of the controls
  # first (boosted trees, cross-fitted)
  Z[, kid := b1 + g1 + b2 + g2]
  oth <- fixest::demean(as.matrix(Z[, .(b59, g59, am, af, ol, k4)]), list(Z$eas), nthreads = 4)
  colnames(oth) <- paste0("d_", colnames(oth))
  FF <- cbind(FX, oth)
  W <- fixest::demean(cbind(Z$ly, Z$kid), list(Z$eas), nthreads = 4)
  # cross-fitted predictions of output and of the number of children
  set.seed(5)
  ea <- unique(Z$ea)
  fold <- sample(rep(1:5, length.out = length(ea)))[match(Z$ea, ea)]
  hat <- sapply(1:2, function(j) {
    p <- numeric(nrow(W))
    for (k in 1:5) {
      tr <- fold != k
      m <- xgb.train(
        list(
          max_depth = 5,
          eta = .08,
          min_child_weight = 50,
          subsample = .7,
          colsample_bytree = .6,
          lambda = 5,
          nthread = 5
        ),
        xgb.DMatrix(FF[tr, ], label = W[tr, j]),
        nrounds = 200
      )
      p[!tr] <- predict(m, xgb.DMatrix(FF[!tr, ]))
    }
    p
  })
  # features of the forest, including indicators of crops grown
  crop <- c(
    "ha_tobacco",
    "ha_groundnut",
    "ha_soya",
    "ha_pigeonpea",
    "ha_rice",
    "ha_cotton",
    "ha_beans",
    "ha_sunflower"
  )
  FH <- cbind(
    FF[, c(xa, "d_lha", "year", "region", "z0")],
    sapply(crop, function(v) as.numeric(Z[[v]] > 0))
  )
  f <- causal_forest(
    FH,
    W[, 1],
    W[, 2],
    Y.hat = hat[, 1],
    W.hat = hat[, 2],
    num.trees = 1000,
    clusters = as.integer(factor(Z$ea)),
    min.node.size = 50,
    num.threads = 6,
    seed = 7
  )
  # average effect, calibration test and effects by group
  # weights for the average effects, computed once as the package does for each call
  v <- regression_forest(
    FH,
    (f$W.orig - f$W.hat)^2,
    clusters = f$clusters,
    num.trees = 500,
    ci.group.size = 1,
    seed = f$seed,
    num.threads = f$num.threads
  )
  dw <- (f$W.orig - f$W.hat) / predict(v)$predictions
  a <- average_treatment_effect(f, debiasing.weights = dw)
  ts <- tryCatch(test_calibration(f), error = function(e) NULL)
  print(a)
  print(ts)
  tau <- predict(f)$predictions
  b <- data.table(group = "all farms", b = a[1], se = a[2], n = nrow(Z))
  Z[, `:=`(
    q = cut(rank(tau), quantile(rank(tau), 0:4 / 4), include.lowest = TRUE, labels = FALSE),
    h3 = cut(ha, quantile(ha, 0:3 / 3), include.lowest = TRUE, labels = FALSE)
  )]
  gg <- list(
    "land, lowest third" = Z$h3 == 1,
    "land, middle third" = Z$h3 == 2,
    "land, highest third" = Z$h3 == 3,
    "male head" = Z$hfem == 0,
    "female head" = Z$hfem == 1,
    "head without schooling" = Z$hgrade == 0,
    "head completed primary school" = Z$hgrade >= 8,
    "tobacco grown" = Z$ha_tobacco > 0,
    "groundnut grown" = Z$ha_groundnut > 0,
    "soya grown" = Z$ha_soya > 0,
    "pigeonpea grown" = Z$ha_pigeonpea > 0,
    "rice grown" = Z$ha_rice > 0,
    "cotton grown" = Z$ha_cotton > 0,
    "none of these crops" = rowSums(as.matrix(Z[, c(
      "ha_tobacco",
      "ha_groundnut",
      "ha_soya",
      "ha_pigeonpea",
      "ha_rice",
      "ha_cotton",
      "ha_beans",
      "ha_sunflower"
    )])) ==
      0,
    "2010-2013" = Z$year <= 2013,
    "2016-2024" = Z$year > 2013,
    "north" = Z$region == 1,
    "centre" = Z$region == 2,
    "south" = Z$region == 3
  )
  b <- rbind(
    b,
    rbindlist(lapply(names(gg), function(n) {
      a <- average_treatment_effect(f, subset = gg[[n]], debiasing.weights = dw)
      data.table(group = n, b = a[1], se = a[2], n = sum(gg[[n]]))
    }))
  )
  if (!is.null(ts)) {
    b <- rbind(
      b,
      data.table(
        group = c("calibration: mean", "calibration: differences"),
        b = ts[, 1],
        se = ts[, 2],
        n = nrow(Z)
      )
    )
  }
  fwrite(b, file.path(EST, "forest.csv"))
  print(b)
  # ten most important features
  vi <- variable_importance(f)
  print(data.table(v = colnames(FH), i = round(vi[, 1], 3))[order(-i)][1:10])
}
