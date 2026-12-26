# ==============================================================================
# Substitution in Equity Portfolios - Replication Package (Shared Library)
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/lib/bb.R
# Purpose: Deal-level Bayesian bootstrap (OLS and 2SLS) with nested fixed effects.
# ==============================================================================

## Bayesian bootstrap (Rubin 1981) for linear and IV regressions whose fixed effects are nested within events.
## Every observation in event e receives the same weight g_e ~ Exp(1) (equivalently Dirichlet(1,...,1) after
## normalization). Because all fixed effects (fund-event, stock-event, event) are nested within events, weights that
## are constant within an event leave the within-event demeaning unchanged. The estimator is then a function of the
## event-level cross products of the demeaned variables, so each draw is exact and costs one matrix product.
suppressMessages({library(data.table); library(fixest)})

BB_REPS <- 9999L

## Demean y, X (and instruments Z) by the fixed effects and collapse cross products by cluster.
## d: data.table; vars: character vector (y first); fe: character vector of fixed-effect columns; cl: cluster column.
bb_prepare <- function(d, vars, fe, cl = "eid", w = NULL) {
  ok <- complete.cases(d[, c(vars, fe, cl), with = FALSE])
  if (!is.null(w)) ok <- ok & !is.na(w) & is.finite(w)
  x <- d[ok]
  w_ok <- if (!is.null(w)) as.double(w[ok]) else NULL
  M <- as.matrix(x[, vars, with = FALSE]); storage.mode(M) <- "double"
  nth <- if (exists("N_THREADS", inherits = TRUE)) as.integer(N_THREADS) else 8L
  if (length(fe)) M <- fixest::demean(M, x[, fe, with = FALSE], weights = w_ok, nthreads = nth)
  p <- ncol(M); idx <- which(upper.tri(diag(p), diag = TRUE), arr.ind = TRUE)
  P <- M[, idx[, 1], drop = FALSE] * M[, idx[, 2], drop = FALSE]
  if (!is.null(w_ok)) P <- P * w_ok
  A <- rowsum(P, x[[cl]], reorder = TRUE)
  list(A = A, idx = idx, vars = vars, p = p, n = nrow(x), G = nrow(A))
}

## Rebuild the symmetric cross-product matrix from a vector of summed products.
.unpack <- function(v, idx, p) { S <- matrix(0, p, p); S[idx] <- v; S[idx[, 2:1]] <- v; S }

## Estimate from summed cross products. ny = 1 (first var is y). nx regressors follow; remaining vars are excluded
## instruments (2SLS with the regressors listed in `endog` instrumented, all other regressors exogenous).
.est <- function(S, nx, nz) {
  y <- 1; X <- 2:(1 + nx)
  if (nz == 0) return(solve(S[X, X, drop = FALSE], S[X, y, drop = FALSE]))
  Z <- (2 + nx):(1 + nx + nz)
  Zall <- c(setdiff(X, attr(S, "endog")), Z)
  SZZ <- S[Zall, Zall, drop = FALSE]; SZX <- S[Zall, X, drop = FALSE]; SZy <- S[Zall, y, drop = FALSE]
  Q <- t(SZX) %*% solve(SZZ, SZX); solve(Q, t(SZX) %*% solve(SZZ, SZy))
}

## Main entry. Returns point estimate, Bayesian bootstrap SD, percentile interval and the draws.
## nx: number of regressors after y; nz: number of excluded instruments; endog: positions (2..1+nx) instrumented.
bb_fit <- function(pr, nx = pr$p - 1L, nz = 0L, endog = integer(0), B = BB_REPS, seed = 20261125L, fun = NULL) {
  set.seed(seed)
  tot <- colSums(pr$A)
  S0 <- .unpack(tot, pr$idx, pr$p); attr(S0, "endog") <- endog
  b0 <- as.vector(.est(S0, nx, nz))
  G <- matrix(rexp(B * pr$G), B, pr$G)
  SB <- G %*% pr$A
  draws <- t(apply(SB, 1, function(v) { S <- .unpack(v, pr$idx, pr$p); attr(S, "endog") <- endog; as.vector(.est(S, nx, nz)) }))
  if (nx == 1) draws <- t(draws)
  nm <- pr$vars[2:(1 + nx)]
  colnames(draws) <- nm; names(b0) <- nm
  out <- list(b = b0, sd = apply(draws, 2, sd), lo = apply(draws, 2, quantile, .025), hi = apply(draws, 2, quantile, .975),
              draws = draws, n = pr$n, G = pr$G, B = B)
  if (!is.null(fun)) { out$fun0 <- fun(b0); out$fun_draws <- apply(draws, 1, fun) }
  out
}

## Convenience: OLS with fixed effects nested in events.
bb_ols <- function(d, y, X, fe, cl = "eid", B = BB_REPS, seed = 20261125L, fun = NULL) {
  pr <- bb_prepare(d, c(y, X), fe, cl); bb_fit(pr, nx = length(X), B = B, seed = seed, fun = fun)
}

## Convenience: 2SLS. X: all regressors (exogenous and endogenous); endog: names in X instrumented by Z.
bb_iv <- function(d, y, X, endog, Z, fe, cl = "eid", B = BB_REPS, seed = 20261125L) {
  stopifnot(all(endog %in% X), length(Z) >= length(endog))
  pr <- bb_prepare(d, c(y, X, Z), fe, cl)
  bb_fit(pr, nx = length(X), nz = length(Z), endog = 1L + match(endog, X), B = B, seed = seed)
}

## Compact printing.
bb_tab <- function(r, digits = 4) {
  data.table(term = names(r$b), est = round(r$b, digits), bb_sd = round(r$sd, digits),
             lo = round(r$lo, digits), hi = round(r$hi, digits), N = r$n, clusters = r$G, B = r$B)
}
