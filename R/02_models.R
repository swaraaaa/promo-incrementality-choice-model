# =============================================================================
# 02_models.R
# Brand choice models for shampoo.
#   M1  Multinomial logit: discount depth + display + mailer feature
#   M2  M1 + last_brand (habit / loyalty)
#   LC  Latent-class logit (household segments), coded from scratch:
#       separates "who the shopper is" (segment) from "what they did last time"
# Validation: fit Jan-Sep 2017, test on Oct-Dec 2017.
# =============================================================================
suppressMessages({library(data.table); library(mlogit)})
set.seed(42)

d <- readRDS("output/choice_long.rds")
alts <- sort(unique(d$alt)); ref <- "M2296"; J <- length(alts)
d[, test := week >= 40]   # Oct-Dec hold-out (weeks 40-53)

to_md <- function(x) dfidx(as.data.frame(x), idx = list("basket_id", "alt"), choice = "choice")

# ---- Standard MNL models -----------------------------------------------------
f1 <- choice ~ discount + display + feature
f2 <- choice ~ discount + display + feature + last_brand
m1 <- mlogit(f1, data = to_md(d), reflevel = ref)
m2 <- mlogit(f2, data = to_md(d), reflevel = ref)

# ---- Latent-class logit (from scratch) --------------------------------------
# Arrays: occasions x alternatives, grouped by household.
setorder(d, household_id, basket_id, alt)
occ <- unique(d[, .(household_id, basket_id, test)])
X_of <- function(v) matrix(d[[v]], ncol = J, byrow = TRUE)
Xd <- X_of("discount"); Xs <- X_of("display"); Xf <- X_of("feature"); Xl <- X_of("last_brand")
Y  <- X_of("choice")
hh_idx <- as.integer(factor(occ$household_id, levels = unique(occ$household_id)))
H <- max(hh_idx)
asc_cols <- which(alts != ref)

class_util <- function(b) {
  # b: 5 ASCs, discount, display, feature, last_brand
  asc <- numeric(J); asc[asc_cols] <- b[1:5]
  sweep(b[6] * Xd + b[7] * Xs + b[8] * Xf + b[9] * Xl, 2, asc, "+")
}
occ_prob <- function(b, rows) {
  V <- class_util(b)[rows, , drop = FALSE]
  V <- V - apply(V, 1, max)
  P <- exp(V) / rowSums(exp(V))
  rowSums(P * Y[rows, , drop = FALSE])
}
K <- 2; np <- 9   # K = 3 gave a degenerate 2% segment and a worse BIC
unpack <- function(theta) {
  B <- matrix(theta[1:(K * np)], nrow = K, byrow = TRUE)
  g <- c(0, theta[(K * np + 1):(K * np + K - 1)])
  list(B = B, pi = exp(g) / sum(exp(g)))
}
hh_lik_matrix <- function(theta, rows) {
  u <- unpack(theta)
  sapply(1:K, function(k) {
    lp <- log(pmax(occ_prob(u$B[k, ], rows), 1e-300))
    exp(rowsum(lp, hh_idx[rows], reorder = TRUE)[, 1])
  })
}
negLL <- function(theta, rows) {
  u <- unpack(theta)
  L <- hh_lik_matrix(theta, rows)
  -sum(log(pmax(L %*% u$pi, 1e-300)))
}

# Analytic gradient (posterior-weighted MNL scores) - makes BFGS ~50x faster
Xlist <- list(Xd, Xs, Xf, Xl)
gradLL <- function(theta, rows) {
  u <- unpack(theta)
  L <- hh_lik_matrix(theta, rows)
  w <- sweep(L, 2, u$pi, "*"); w <- w / pmax(rowSums(w), 1e-300)     # H_rows x K
  hrows <- sort(unique(hh_idx[rows]))
  wt_occ <- w[match(hh_idx[rows], hrows), , drop = FALSE]
  g <- numeric(length(theta))
  for (k in 1:K) {
    V <- class_util(u$B[k, ])[rows, , drop = FALSE]; V <- V - apply(V, 1, max)
    P <- exp(V) / rowSums(exp(V))
    R <- (Y[rows, , drop = FALSE] - P) * wt_occ[, k]
    g_asc <- colSums(R)[asc_cols]
    g_x <- sapply(Xlist, function(X) sum(R * X[rows, , drop = FALSE]))
    g[((k - 1) * np + 1):(k * np)] <- c(g_asc, g_x)
  }
  g[(K * np + 1):(K * np + K - 1)] <- (colSums(w) - nrow(w) * u$pi)[-1]
  -g
}

fit_lc <- function(rows, starts = 8) {
  b2 <- coef(m2)
  base <- c(b2[grep("Intercept", names(b2))], b2[c("discount", "display", "feature", "last_brand")])
  best <- NULL
  for (s in 1:starts) {
    th0 <- c(as.vector(t(sapply(1:K, function(k) base + rnorm(np, 0, 0.7)))), rnorm(K - 1, 0, 0.3))
    fit <- try(optim(th0, negLL, gradLL, rows = rows, method = "BFGS",
                     control = list(maxit = 2000, reltol = 1e-10)), silent = TRUE)
    if (!inherits(fit, "try-error") && (is.null(best) || fit$value < best$value)) best <- fit
  }
  best
}

train_rows <- which(!occ$test); test_rows <- which(occ$test)
lc_full <- fit_lc(seq_len(nrow(occ)))
lc_hess <- optimHess(lc_full$par, negLL, gradLL, rows = seq_len(nrow(occ)))
lc_vcov <- MASS::ginv(lc_hess)
lc_se <- sqrt(pmax(diag(lc_vcov), 0))
u_full <- unpack(lc_full$par)

# Household segment membership (posterior)
Lh <- hh_lik_matrix(lc_full$par, seq_len(nrow(occ)))
post <- sweep(Lh, 2, u_full$pi, "*"); post <- post / rowSums(post)
hh_class <- data.table(household_id = unique(occ$household_id), post)
setnames(hh_class, c("household_id", paste0("p_class", 1:K)))
hh_class[, class := max.col(post)]

# ---- Out-of-sample validation (train Jan-Sep, test Oct-Dec) ------------------
m1_tr <- mlogit(f1, data = to_md(d[test == FALSE]), reflevel = ref)
m2_tr <- mlogit(f2, data = to_md(d[test == FALSE]), reflevel = ref)
lc_tr <- fit_lc(train_rows, starts = 5)

mnl_test <- function(m) {
  # Score test occasions with the estimated coefficients directly
  # (same utility code as the latent-class model, with one segment).
  b <- coef(m); bb <- c(b[grep("Intercept", names(b))], b["discount"], b["display"], b["feature"],
                        if ("last_brand" %in% names(b)) b["last_brand"] else 0)
  asc <- numeric(J); asc[asc_cols] <- bb[1:5]
  V <- sweep(bb[6] * Xd + bb[7] * Xs + bb[8] * Xf + bb[9] * Xl, 2, asc, "+")[test_rows, ]
  V <- V - apply(V, 1, max); P <- exp(V) / rowSums(exp(V))
  yt <- Y[test_rows, ]
  c(ll = sum(log(rowSums(P * yt))), hit = mean(max.col(P) == max.col(yt)))
}
lc_test <- function(fit) {
  u <- unpack(fit$par)
  # use each household's posterior from TRAINING data as segment weights
  Ltr <- hh_lik_matrix(fit$par, train_rows)
  w_tr <- sweep(Ltr, 2, u$pi, "*"); w_tr <- w_tr / rowSums(w_tr)
  w <- matrix(rep(u$pi, each = H), nrow = H)          # new households: prior
  seen <- sort(unique(hh_idx[train_rows])); w[seen, ] <- w_tr
  P <- Reduce(`+`, lapply(1:K, function(k) {
    V <- class_util(u$B[k, ])[test_rows, ]; V <- V - apply(V, 1, max)
    w[hh_idx[test_rows], k] * exp(V) / rowSums(exp(V))
  }))
  yt <- Y[test_rows, ]
  c(ll = sum(log(rowSums(P * yt))), hit = mean(max.col(P) == max.col(yt)))
}
null_test <- {
  sh <- colMeans(Y[train_rows, ]); yt <- Y[test_rows, ]
  c(ll = sum(log(as.vector(yt %*% sh))), hit = mean(which.max(sh) == max.col(yt)))
}
validation <- rbind(
  "Market share only (benchmark)" = null_test,
  "M1 price + promo"              = mnl_test(m1_tr),
  "M2 + last brand (habit)"       = mnl_test(m2_tr),
  "LC 2 shopper segments"         = lc_test(lc_tr))
validation <- data.table(model = rownames(validation), validation)
validation[, n_test := length(test_rows)]

# ---- Save ---------------------------------------------------------------------
fit_table <- data.table(
  model = c("M1 price + promo", "M2 + last brand", "LC 2 segments"),
  logLik = c(as.numeric(logLik(m1)), as.numeric(logLik(m2)), -lc_full$value),
  n_par = c(length(coef(m1)), length(coef(m2)), length(lc_full$par)))
fit_table[, BIC := -2 * logLik + n_par * log(nrow(occ))]

lc_coef <- data.table(class = rep(1:K, each = np),
  term = rep(c(paste0("ASC_", alts[asc_cols]), "discount", "display", "feature", "last_brand"), K),
  estimate = lc_full$par[1:(K * np)], se = lc_se[1:(K * np)])
lc_coef[, z := estimate / se]

saveRDS(list(m1 = m1, m2 = m2, lc = lc_full, lc_vcov = lc_vcov, lc_unpacked = u_full, lc_coef = lc_coef,
             hh_class = hh_class, alts = alts, ref = ref, validation = validation,
             fit_table = fit_table), "output/models.rds")
fwrite(lc_coef, "output/latent_class_coefficients.csv")
fwrite(validation, "output/validation.csv")
fwrite(fit_table, "output/model_fit.csv")
fwrite(data.table(term = names(coef(m2)), estimate = coef(m2),
                  se = sqrt(diag(vcov(m2))))[, z := estimate / se], "output/mnl_m2_coefficients.csv")

cat("\n== M1 ==\n"); print(summary(m1)$CoefTable)
cat("\n== M2 ==\n"); print(summary(m2)$CoefTable)
cat("\n== Latent class: segment sizes ==\n"); print(round(u_full$pi, 3))
print(dcast(lc_coef, term ~ class, value.var = "estimate"))
print(dcast(lc_coef, term ~ class, value.var = "z"))
cat("\n== Fit ==\n"); print(fit_table)
cat("\n== Out-of-sample (Oct-Dec) ==\n"); print(validation)
