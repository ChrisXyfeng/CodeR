# WP6 Case A: External-control single-arm / target-trial-emulation synthetic evaluation
# TEST_ONLY synthetic data; no real patients; no regulatory acceptance.
# Author: DeepSeek V4 Pro, 2026-12-21. R 4.6.0.
# Implementation notes (verified in this build):
#  - avoid `z < -qnorm(alpha)`; use explicit numeric critical value
#  - never pass a function's own formal name (e.g. rr_treat = rr_treat) into a helper that is
#    evaluated lazily under the same name: R resolves it to the formal (self-reference) and
#    corrupts the call. Use distinct local names.
#  - vectorised replicates via vapply; verified against replicate().

set.seed(20261221)
zcrit <- 1.959964  # two-sided alpha 0.05

gen_arm <- function(n, arm, p_X = 0.5, risk0 = 0.30, risk1 = 0.50, ratio = 1.0, misc = 0.0) {
  X <- ifelse(runif(n) < p_X, 1, 0)
  r0 <- ifelse(X == 1, risk1, risk0)
  r1 <- r0 * ratio
  # IMPORTANT: arm is scalar; ifelse(arm == 1, r1, r0) returns length-1! use vector index.
  p <- if (arm == 1) r1 else r0
  Y <- ifelse(runif(n) < p, 1, 0)
  if (misc > 0) {
    flip <- ifelse(runif(n) < misc, 1, 0)
    Y <- ifelse(flip == 1, 1 - Y, Y)
  }
  data.frame(X = X, A = arm, Y = Y)
}

# One replicate: returns c(unadj_rd, adj_rd, unadj_z, adj_z)
one_rep <- function(n_t, n_c, ratio = 1.0, misc = 0.0) {
  d <- rbind(gen_arm(n_t, 1, ratio = ratio, misc = misc),
             gen_arm(n_c, 0, ratio = ratio, misc = misc))
  t <- mean(d$Y[d$A == 1]); c <- mean(d$Y[d$A == 0])
  unadj_rd <- t - c
  su <- sqrt(t * (1 - t) / n_t + c * (1 - c) / n_c + 1e-12)
  pX <- mean(d$X)
  r1 <- mean(d$Y[d$A == 1 & d$X == 1]); r0 <- mean(d$Y[d$A == 1 & d$X == 0])
  c1 <- mean(d$Y[d$A == 0 & d$X == 1]); c0 <- mean(d$Y[d$A == 0 & d$X == 0])
  adj_rd <- (pX * r1 + (1 - pX) * r0) - (pX * c1 + (1 - pX) * c0)
  n11 <- sum(d$A == 1 & d$X == 1); n10 <- sum(d$A == 1 & d$X == 0)
  n01 <- sum(d$A == 0 & d$X == 1); n00 <- sum(d$A == 0 & d$X == 0)
  va <- pX^2 * (r1 * (1 - r1) / max(n11, 1) + c1 * (1 - c1) / max(n01, 1)) +
        (1 - pX)^2 * (r0 * (1 - r0) / max(n10, 1) + c0 * (1 - c0) / max(n00, 1))
  sa <- sqrt(va + 1e-12)
  c(unadj_rd, adj_rd, unadj_rd / su, adj_rd / sa)
}

sim_run <- function(n_sim, n_t = 200, n_c = 400, ratio = 1.0, misc = 0.0) {
  m <- vapply(seq_len(n_sim), function(i) one_rep(n_t, n_c, ratio, misc), numeric(4))
  unadj_rd <- m[1, ]; adj_rd <- m[2, ]; zu <- m[3, ]; za <- m[4, ]
  list(unadj_rd = unadj_rd, adj_rd = adj_rd,
       unadj_rej = mean(abs(zu) > zcrit), adj_rej = mean(abs(za) > zcrit),
       bias_un = mean(unadj_rd), bias_ad = mean(adj_rd),
       sd_un = sd(unadj_rd), sd_ad = sd(adj_rd))
}

cat("=== WP6 Case A: external-control TTE synthetic OC (R", as.character(getRversion()), ") ===\n")
cat("Design: 2 strata X (P=0.5); control risk 0.30/0.50 by X; treated risk = control * ratio; n_t=200,n_c=400; n_sim=2000\n")
r_null <- sim_run(n_sim = 2000, ratio = 1.0)
cat(sprintf("NULL (ratio=1.0): unadj bias=%+.4f typeI=%.3f | adj bias=%+.4f typeI=%.3f\n",
            r_null$bias_un, r_null$unadj_rej, r_null$bias_ad, r_null$adj_rej))
r_alt <- sim_run(n_sim = 2000, ratio = 0.70)
cat(sprintf("ALT  (ratio=0.70): unadj bias=%+.4f reject=%.3f | adj bias=%+.4f reject=%.3f\n",
            r_alt$bias_un, r_alt$unadj_rej, r_alt$bias_ad, r_alt$adj_rej))
r_mis <- sim_run(n_sim = 2000, ratio = 1.0, misc = 0.10)
cat(sprintf("NULL +10%% outcome misclass: adj bias=%+.4f typeI=%.3f\n", r_mis$bias_ad, r_mis$adj_rej))
cat("MCSE typeI (n=2000, p=0.05):", sprintf("%.4f", sqrt(0.05 * 0.95 / 2000)), "\n")
cat("SD of replicate RD (null): unadj=", sprintf("%.4f", r_null$sd_un), " adj=", sprintf("%.4f", r_null$sd_ad), "\n")
cat("Method note: adjusted uses G-formula standardisation; unadjusted uses crude arm risks.\n")