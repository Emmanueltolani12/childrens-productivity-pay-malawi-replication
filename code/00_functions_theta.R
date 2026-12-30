# 00_functions_theta.R -- Estimators of theta, the number of adult days that one child day replaces, from log(output)
#   = b * log(adult days + theta * child days) + controls + effects. Sourced, not run.
# Input:  none (functions take a data.table of farms or plots)
# Output: none (defines CTRL, IV0, theta_iv, theta_core, theta_nls, fmt)

# ------------------------------------------------------------------------------
# 1. Setup, default controls and instruments
# ------------------------------------------------------------------------------
suppressMessages(library(fixest))
setFixest_notes(FALSE)
# Controls: area and its square, head (sex, age, schooling), members 0-4 and 65+
CTRL <- "lha + I(lha^2) + hfem + hage + I(hage^2) + hg + k4 + ol"
# Instruments: boys and girls aged 10-13 and 14-17, men and women aged 18-64
IV0 <- c("b1", "g1", "b2", "g2", "am", "af")
# Values of theta tried
GRID <- c(seq(-.2, 2.5, .05), seq(2.75, 8, .25))

# ------------------------------------------------------------------------------
# 2. GMM with household members as instruments
# ------------------------------------------------------------------------------
# Continuously updated GMM over a grid of theta, moments clustered by enumeration area.
# In: data d_, instrument names, controls, effects fe, child days kid, other labour base.
# Out: the list returned by theta_core().
theta_iv <- function(
  d_,
  inst,
  ctrl = CTRL,
  fe = "eas",
  kid = "dkid",
  base = c("dad", "hired"),
  grid = GRID,
  res = NULL,
  boot = 0
) {
  need_ <- unique(c(
    intersect(all.vars(as.formula(paste("~", ctrl))), names(d_)),
    inst,
    kid,
    base,
    "ly",
    fe,
    "ea"
  ))
  d <- as.data.table(as.list(d_)[need_])
  d <- d[complete.cases(d)]
  # drop cells with one observation (three passes)
  for (q in 1:3) {
    d <- d[, if (.N > 1) .SD, by = fe]
  }
  l <- as.list(d)
  B <- Reduce(`+`, l[base])
  K <- l[[kid]]
  X <- model.matrix(as.formula(paste("~", ctrl)), d)[, -1, drop = FALSE]
  # log effective labour for each theta on the grid (floor of half a day)
  Lg <- sapply(grid, function(t) log(pmax(B + t * K, .5)))
  # remove the effects from all variables, then the controls (residuals R)
  M <- fixest::demean(
    cbind(l$ly, do.call(cbind, l[inst]), Lg, X),
    as.data.frame(l[fe]),
    nthreads = 2
  )
  ni <- length(inst)
  p <- 1 + ni + length(grid)
  R <- qr.resid(qr(M[, -(1:p), drop = FALSE]), M[, 1:p])
  cl <- factor(l$ea)
  r <- theta_core(
    R[, 1],
    R[, 2:(1 + ni), drop = FALSE],
    R[, (2 + ni):p],
    as.integer(cl),
    grid,
    boot
  )
  r$clusters <- levels(cl)
  r
}
# In: outcome y, instruments Z, log labour L (one column per grid value), cluster id cl.
# Out: theta, its 95% set (lo, hi), beta and its set (blo, bhi), J test, profile, bootstrap, and
#   reg    joint 95% region: lowest and highest beta accepted at each accepted theta. The smallest and
#          largest value of a function of theta and beta over it is the 95% set of that function.
#   sw     set of Stock and Wright (2000), valid also with weak instruments
theta_core <- function(y, Z, L, cl, grid, boot = 0) {
  # y, Z and L are already net of controls and effects
  ni <- ncol(Z)
  c95 <- qchisq(.95, 1)
  # moment sums by cluster
  Zy <- rowsum(Z * y, cl)
  ZL <- lapply(seq_along(grid), function(i) rowsum(Z * L[, i], cl))
  # objective as a function of beta at grid point i, for cluster weights w
  obj <- function(i, w) {
    M <- cbind(Zy, ZL[[i]])
    g <- colSums(w * M)
    S <- crossprod(M * sqrt(w))
    k <- seq_len(ni)
    gy <- g[k]
    gl <- g[-k]
    Syy <- S[k, k]
    Sll <- S[-k, -k]
    Syl <- S[k, -k] + S[-k, k]
    function(b) {
      m <- gy - b * gl
      sum(m * solve(Syy - b * Syl + b^2 * Sll, m))
    }
  }
  # minimum over beta at each theta
  Jf <- function(w) {
    sapply(seq_along(grid), function(i) {
      o <- optimize(obj(i, w), c(-.3, 1.5))
      c(o$objective, o$minimum)
    })
  }
  w1 <- rep(1, nrow(Zy))
  J <- Jf(w1)
  # estimate: theta with the lowest objective; 95% set: values within the chi2(1) limit
  i <- which.min(J[1, ])
  ci <- grid[J[1, ] - J[1, i] < c95]
  sw <- grid[J[1, ] < qchisq(.95, ni - 1)]
  # accepted values of beta at each accepted theta
  bb <- seq(-.3, 1.5, .002)
  reg <- rbindlist(lapply(which(J[1, ] - J[1, i] < c95), function(j) {
    ok <- c(J[2, j], bb[sapply(bb, obj(j, w1)) - J[1, i] < c95])
    data.table(theta = grid[j], beta = range(ok))
  }))
  out <- list(
    theta = grid[i],
    lo = min(ci),
    hi = max(ci),
    beta = J[2, i],
    blo = min(reg$beta),
    bhi = max(reg$beta),
    J = J[1, i],
    df = ni - 2,
    p = pchisq(J[1, i], ni - 2, lower.tail = FALSE),
    n = length(y),
    swlo = if (length(sw)) min(sw) else NA_real_,
    swhi = if (length(sw)) max(sw) else NA_real_,
    prof = data.table(grid = grid, J = J[1, ], beta = J[2, ]),
    reg = reg
  )
  # bootstrap over clusters: (theta, beta) for each draw, and the weights of the clusters
  if (boot > 0) {
    set.seed(20261226)
    out$bootw <- rmultinom(boot, nrow(Zy), rep(1, nrow(Zy)))
    out$boot <- t(apply(out$bootw, 2, function(w) {
      j <- tryCatch(Jf(w), error = function(e) NULL)
      if (is.null(j)) {
        c(NA, NA)
      } else {
        q <- which.min(j[1, ])
        c(grid[q], j[2, q])
      }
    }))
  }
  out
}
# Smallest and largest value of f(beta, theta) over the joint 95% region of an estimate; f may
# return several values. f is monotone in beta, which is why the ends of beta are enough.
over <- function(reg, f) {
  sapply(seq_len(nrow(reg)), function(i) f(reg$beta[i], reg$theta[i]))
}
# ------------------------------------------------------------------------------
# 3. Nonlinear least squares with reported days taken as exact
# ------------------------------------------------------------------------------
# Gauss-Newton steps on fixed-effects regressions, errors clustered by enumeration area.
# In: data d_, adult labour columns base, child or other day columns kids, controls X, fe.
# Out: theta and se (one per column in kids), beta, its se, number of observations.
theta_nls <- function(d_, base, kids, X, fe, start = .3) {
  d <- copy(d_)
  B <- Reduce(`+`, as.list(d)[base])
  d <- d[B > 0]
  B <- B[B > 0]
  K <- do.call(cbind, as.list(d)[kids])
  th <- rep(start, length(kids))
  gn <- paste0("G", seq_along(kids))
  for (it in 1:60) {
    E <- pmax(B + drop(K %*% th), .25)
    set(d, j = "L", value = log(E))
    for (v in seq_along(kids)) {
      set(d, j = gn[v], value = K[, v] / E)
    }
    m <- feols(
      as.formula(paste("ly ~ L +", paste(gn, collapse = "+"), "+", X, "|", fe)),
      d,
      cluster = ~ea
    )
    st <- coef(m)[gn] / coef(m)["L"]
    th <- th + .8 * st
    if (max(abs(st)) < 1e-4) break
  }
  list(
    theta = setNames(th, kids),
    se = setNames(se(m)[gn] / coef(m)["L"], kids),
    beta = unname(coef(m)["L"]),
    bse = unname(se(m)["L"]),
    n = nobs(m)
  )
}

# ------------------------------------------------------------------------------
# 4. GMM with separate weights for several groups of workers
# ------------------------------------------------------------------------------
# Labour is base + sum of w[k] * days of group k. The objective is that of theta_core(), minimised over
# beta for given weights and over the weights by a direct search.
# In: data d_, matrix or data.table of days K (one column per group), days with weight one base.
# Out: weights with 95% sets (all other parameters minimised out), beta, J test, and the function
#      q(k, v): distance from the minimum if the weights k are set to v.
theta_multi <- function(d_, K, base, ctrl = CTRL, inst = IV0, limits = c(0, 4)) {
  v <- unique(c(all.vars(as.formula(paste("~", ctrl))), inst, "ly", "eas", "ea"))
  d <- as.data.table(as.list(d_)[v])
  kn <- names(K)
  d[, (paste0("K_", kn)) := K]
  d[, B_ := base]
  d <- d[complete.cases(d)]
  for (q in 1:3) {
    d <- d[, if (.N > 1) .SD, by = eas]
  }
  X <- model.matrix(as.formula(paste("~", ctrl)), d)[, -1]
  g <- as.data.frame(d[, .(eas)])
  ni <- length(inst)
  M <- fixest::demean(cbind(d$ly, as.matrix(d[, ..inst]), X), g, nthreads = 2)
  Q <- qr(M[, -(1:(1 + ni))])
  R <- qr.resid(Q, M[, 1:(1 + ni)])
  cl <- as.integer(factor(d$ea))
  Km <- as.matrix(d[, paste0("K_", kn), with = FALSE])
  Zy <- rowsum(R[, -1] * R[, 1], cl)
  J <- function(w, full = FALSE) {
    L <- qr.resid(Q, fixest::demean(log(pmax(d$B_ + drop(Km %*% w), .5)), g, nthreads = 2)[, 1])
    MM <- cbind(Zy, rowsum(R[, -1] * L, cl))
    s <- colSums(MM)
    S <- crossprod(MM)
    k <- 1:ni
    fn <- function(b) {
      m <- s[k] - b * s[-k]
      sum(m * solve(S[k, k] - b * (S[k, -k] + S[-k, k]) + b^2 * S[-k, -k], m))
    }
    o <- optimize(fn, c(-.3, 1.5))
    if (full) c(J = o$objective, beta = o$minimum) else o$objective
  }
  p <- length(kn)
  best <- optim(rep(.8, p), J, method = if (p == 1) "Brent" else "Nelder-Mead",
    lower = if (p == 1) limits[1] else -Inf, upper = if (p == 1) limits[2] else Inf,
    control = if (p == 1) list() else list(maxit = 200, reltol = 1e-6))
  J0 <- best$value
  # distance from the minimum with the weights k fixed at v, the others chosen freely
  q <- function(k, v) {
    o <- setdiff(seq_len(p), k)
    h <- function(z) {
      w <- numeric(p)
      w[k] <- v
      w[o] <- z
      J(w)
    }
    if (!length(o)) return(h(numeric()) - J0)
    if (length(o) == 1) return(optimize(h, limits, tol = .01)$objective - J0)
    optim(best$par[o], h, control = list(maxit = 80, reltol = 1e-5))$value - J0
  }
  # ends of the 95% sets by bisection on each side of the estimate
  end <- function(k, to) {
    a <- best$par[k]
    if (q(k, to) < qchisq(.95, 1)) return(to)
    for (i in 1:10) {
      m <- (a + to) / 2
      if (q(k, m) < qchisq(.95, 1)) a <- m else to <- m
    }
    a
  }
  list(
    est = data.table(
      group = kn, theta = best$par,
      lo = sapply(seq_len(p), end, to = limits[1]), hi = sapply(seq_len(p), end, to = limits[2])
    ),
    beta = J(best$par, TRUE)[["beta"]], J = J0, df = ni - p - 1,
    p = pchisq(J0, ni - p - 1, lower.tail = FALSE), n = nrow(d), q = q
  )
}

# ------------------------------------------------------------------------------
# 5. Number format
# ------------------------------------------------------------------------------
# Number to text with k decimals and thousands separator
fmt <- function(x, k = 2) formatC(x, format = "f", digits = k, big.mark = ",")
