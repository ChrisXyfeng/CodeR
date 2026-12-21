# WP6 Case B: Hybrid randomisation + external information borrowing synthetic OC
# TEST_ONLY synthetic; no real patients; no regulatory acceptance. DeepSeek V4 Pro, 2026-12-21. R 4.6.0.
# Design: small concurrent RCT (n_t, n_c) + external historical control (n_h, event prob p_h).
# Methods:
#   (1) power prior control augmentation with fixed weight w (in the Beta pseudo-count scale)
#   (2) robust/commensurate mixture prior: w in {0, w_max} with half-half mixture
#   (3) zero borrowing (reference)
# Success rule: P(p_t < p_c | data) > 0.975 (one-sided Bayesian decision).
# Evaluated under null (p_t = p_c) with several history drift scenarios, and alternative.

set.seed(20261221)

# Beta-binomial posterior for control with power prior (pseudo counts a0,b0 = w*(n_h*p_h, n_h*(1-p_h)))
# Probability that treated proportion < control proportion, computed by integrating over p_c ~ Beta
# and treating p_t ~ Beta(yt+1, nt-yt+1): exact by binomial expectation of Beta CDF.
post_prob_lt <- function(yt, nt, yc, nc, a0, b0, nq = 64L) {
  # quadrature nodes for p_c posterior Beta(1+yc+a0, 1+nc-yc+b0)
  A <- 1 + yc + a0; B <- 1 + nc - yc + b0
  # sample/quadrature of p_c: use beta quantiles via qbeta at midpoints (deterministic)
  us <- (seq_len(nq) - 0.5) / nq
  pc <- qbeta(us, A, B)
  # P(p_t < pc) for p_t ~ Beta(yt+1, nt-yt+1)
  mean(pbeta(pc, yt + 1, nt - yt + 1))
}

zero_prob_lt <- function(yt, nt, yc, nc) post_prob_lt(yt, nt, yc, nc, 0, 0)

# robust mixture: prior weight w drawn from mixture with mass at 0 and w_max
robust_prob_lt <- function(yt, nt, yc, nc, w_max, p_h, n_h) {
  p_borrow <- post_prob_lt(yt, nt, yc, nc, w_max * n_h * p_h, w_max * n_h * (1 - p_h))
  p_zero <- post_prob_lt(yt, nt, yc, nc, 0, 0)
  # posterior mixture weights proportional to prior mixture weights (0.5/0.5) * marginal likelihood
  # marginal likelihood under power prior ~ Beta-binomial:
  ll_borrow <- lbeta(1 + yc + w_max * n_h * p_h, 1 + nc - yc + w_max * n_h * (1 - p_h)) - lbeta(1 + w_max * n_h * p_h, 1 + w_max * n_h * (1 - p_h))
  ll_zero <- lbeta(1 + yc, 1 + nc - yc) - lbeta(1, 1)
  # add binomial coefficients common: cancel in ratio
  ml_borrow <- exp(ll_borrow + lchoose(nc, yc))
  ml_zero <- exp(ll_zero + lchoose(nc, yc))
  w1 <- 0.5 * ml_borrow; w0 <- 0.5 * ml_zero
  (w1 * p_borrow + w0 * p_zero) / (w1 + w0)
}

# One replicate: returns vector of probabilities for methods
one_rep <- function(nt, nc, p_t, p_c, p_h, n_h, w, w_max) {
  yt <- rbinom(1, nt, p_t); yc <- rbinom(1, nc, p_c)
  c(zero = zero_prob_lt(yt, nt, yc, nc),
    fixed = post_prob_lt(yt, nt, yc, nc, w * n_h * p_h, w * n_h * (1 - p_h)),
    robust = robust_prob_lt(yt, nt, yc, nc, w_max, p_h, n_h))
}

run_scenario <- function(n_sim = 2000, nt = 60, nc = 60, p_t = 0.30, p_c = 0.30, p_h = 0.30, n_h = 120,
                         w = 0.5, w_max = 0.5) {
  m <- vapply(seq_len(n_sim), function(i) one_rep(nt, nc, p_t, p_c, p_h, n_h, w, w_max), numeric(3))
  # reject = P(p_t < p_c | data) > 0.975
  rej <- rowMeans(m > 0.975)
  list(rej = rej, prob_mean = rowMeans(m))
}

cat("=== WP6 Case B: hybrid borrowing OC (R", as.character(getRversion()), ") ===\n")
cat("nt=60 nc=60, n_h=120, w=0.5 fixed power prior, w_max=0.5 robust mixture; n_sim=2000; success P(p_t<p_c|data)>0.975\n")
cat("--- NULL p_t=p_c=0.30 (type I error) ---\n")
s0 <- run_scenario(p_h = 0.30); cat(sprintf("no drift   : zero=%.3f fixed=%.3f robust=%.3f\n", s0$rej[1], s0$rej[2], s0$rej[3]))
s1 <- run_scenario(p_h = 0.35); cat(sprintf("+0.05 drift: zero=%.3f fixed=%.3f robust=%.3f\n", s1$rej[1], s1$rej[2], s1$rej[3]))
s2 <- run_scenario(p_h = 0.40); cat(sprintf("+0.10 drift: zero=%.3f fixed=%.3f robust=%.3f\n", s2$rej[1], s2$rej[2], s2$rej[3]))
cat("--- ALT p_t=0.21, p_c=0.30 (power) ---\n")
s3 <- run_scenario(p_t = 0.21, p_c = 0.30, p_h = 0.30); cat(sprintf("no drift   : zero=%.3f fixed=%.3f robust=%.3f\n", s3$rej[1], s3$rej[2], s3$rej[3]))
s4 <- run_scenario(p_t = 0.21, p_c = 0.30, p_h = 0.35); cat(sprintf("+0.05 drift: zero=%.3f fixed=%.3f robust=%.3f\n", s4$rej[1], s4$rej[2], s4$rej[3]))
cat("MCSE ~", sprintf("%.4f", sqrt(0.05*0.95/2000)), "for type I; synthetic only.\n")