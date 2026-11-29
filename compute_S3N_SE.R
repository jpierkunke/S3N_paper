# compute_S3N_SE.R -- run from S3N_paper on the cluster
#
# Computes model-based standard errors for the S3N fixed effects in each
# benchmark replicate, then checks calibration and 95% CI coverage
#
# Usage:
# for test run:
# sbatch --mem=4G --time=00:30:00 --cpus-per-task=1 --output=s3n_se_test_%j.out compute_S3N_SE.sh test
# cat $(ls -t s3n_se_test_*.out | head -1)
# for full run:
# sbatch compute_S3N_SE.sh
# tail -f $(ls -t s3n_se_*.out | grep -v test | head -1)

library(tidyverse); library(sf); library(Matrix); library(parallel)

sim_dir <- "bench_results/"
pw_dir  <- "pwdists/output_obsobs/"

# SEs of the fixed effects from (X' Sigma_tilde^{-1} X)^{-1}, where Sigma_tilde
# is the NNGP covariance built from the fitted covariance parameters and the
# same neighbor sets used in estimation
# - dist and wt are the obs-obs matrices as saved (one triangle stored,
#   weights with 1s on the diagonal); they are symmetrized on the fly
nngp_beta_se <- function(X, s2, t2, lambda, nb, dist, wt) {
  covf <- function(i, j) {
    D <- dist[i, j, drop = FALSE] + t(dist[j, i, drop = FALSE])
    W <- wt[i, j, drop = FALSE]   + t(wt[j, i, drop = FALSE])
    C <- W * s2 * exp(-D / lambda)
    C[outer(i, j, "==")] <- s2 + t2
    C
  }
  n <- nrow(X); lu <- nb$nnIndxLU; start <- lu[1:n]; cnt <- lu[(n + 1):(2 * n)]
  r <- c <- v <- vector("list", n); d <- numeric(n)
  for (i in seq_len(n)) {
    if (cnt[i] == 0) { d[i] <- s2 + t2; next }
    N <- nb$nnIndx[start[i] + seq_len(cnt[i])] + 1       # 0-based -> 1-based
    a <- solve(covf(N, N), covf(N, i))                    # m x 1
    d[i] <- s2 + t2 - drop(covf(i, N) %*% a)              # 1 x m times m x 1
    r[[i]] <- rep(i, length(N)); c[[i]] <- N; v[[i]] <- a
  }
  if (any(d <= 0)) warning(sum(d <= 0), " nonpositive conditional variances set to 1e-10")
  d <- pmax(d, 1e-10)
  A  <- sparseMatrix(unlist(r), unlist(c), x = unlist(v), dims = c(n, n))
  Xw <- Diagonal(x = 1 / sqrt(d)) %*% (Diagonal(n) - A) %*% X
  sqrt(diag(solve(crossprod(Xw))))
}

# rebuild s3nparams from the saved results files
files <- list.files(sim_dir, pattern = "^S3N_results_network", full.names = TRUE)
s3nparams <- map_dfr(files, \(f) {
  load(f)
  p <- str_split_1(basename(f), "[_.]")
  tibble(network = parse_number(p[3]), nobs = parse_number(p[4]), rep = parse_number(p[5]),
         beta_1 = params[1], beta_2 = params[2],
         sigma_sq = params[3], tau_sq = params[4], lambda = params[5])
})
message("Found ", nrow(s3nparams), " S3N results files")

# load one replicate's data and compute its SEs (errors propagate)
se_for_row <- function(k) {
  x  <- s3nparams[k, ]
  rp <- str_pad(x$rep, 2, pad = "0")
  load(paste0(sim_dir, "simobs_network", x$network, "_nobs", x$nobs, "_rep", rp, ".rda"))
  load(paste0(pw_dir, "obsobs_dist_wt_nw", x$network, "_nobs", x$nobs, "_rep", rp, ".rda"))
  load(paste0(pw_dir, "obs_neighbors_nw",  x$network, "_nobs", x$nobs, "_rep", rp, ".rda"))
  X <- cbind(1, st_drop_geometry(obs)$Elevation)
  nngp_beta_se(X, x$sigma_sq, x$tau_sq, x$lambda, obs_neighbors, obsobs_dist, obsobs_wt)
}

# wrapper for the full run: report failures in the log and record NA
one_rep <- function(k) {
  x <- s3nparams[k, ]
  out <- tryCatch(se_for_row(k), error = \(e) {
    message("Row ", k, " (nw ", x$network, ", nobs ", x$nobs, ", rep ", x$rep, "): ",
            conditionMessage(e))
    c(NA_real_, NA_real_)
  })
  tibble(se_beta_1 = out[1], se_beta_2 = out[2])
}

# --- test mode: one Network 1 replicate ---
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0 && args[1] == "test") {
  k <- which(s3nparams$network == 1)[1]
  print(s3nparams[k, ])
  print(system.time(se <- se_for_row(k)))
  cat("SE(beta_0) =", se[1], "  (Network 1 Monte Carlo SD for beta_0 is about 1.37)\n")
  cat("SE(beta_1) =", se[2], "  (Network 1 Monte Carlo SD for beta_1 is about 0.0127)\n")
  quit(save = "no")
}

# --- run everything ---
# Each 10,000-obs replicate loads ~1.6 GB of matrices, so keep cores modest.
ncores <- as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", "1"))
message("Running ", nrow(s3nparams), " replicates on ", ncores, " cores")
res <- mclapply(seq_len(nrow(s3nparams)), one_rep, mc.cores = ncores)
bad <- !map_lgl(res, is_tibble)          # a crashed worker returns an error object
if (any(bad)) message(sum(bad), " rows failed inside mclapply (possibly out of memory)")
res[bad] <- list(tibble(se_beta_1 = NA_real_, se_beta_2 = NA_real_))
s3n_se <- bind_cols(s3nparams, bind_rows(res))
saveRDS(s3n_se, file.path(sim_dir, "s3n_fixed_effect_se.rds"))
message("Saved ", file.path(sim_dir, "s3n_fixed_effect_se.rds"))

# --- calibration check: model SE vs. actual spread across replicates ---
# Ratios near 1 (roughly 0.8-1.2 with 50 reps) indicate calibrated SEs.
cat("\nCalibration by network and nobs:\n")
s3n_se |>
  group_by(network, nobs) |>
  summarize(mean_se_b0 = mean(se_beta_1, na.rm = TRUE), mc_sd_b0 = sd(beta_1),
            ratio_b0   = mean_se_b0 / mc_sd_b0,
            mean_se_b1 = mean(se_beta_2, na.rm = TRUE), mc_sd_b1 = sd(beta_2),
            ratio_b1   = mean_se_b1 / mc_sd_b1,
            n_missing  = sum(is.na(se_beta_1)), .groups = "drop") |>
  print(n = 50, width = Inf)

# --- 95% CI coverage, pooled by network as in Tables 1-2 ---
# (beta_1 and beta_2 in the code are beta_0 and beta_1 in the paper)
cat("\nCoverage by network:\n")
s3n_se |>
  mutate(cov_b0 = abs(beta_1 - (-44)) < 1.96 * se_beta_1,
         cov_b1 = abs(beta_2 - 0.5)   < 1.96 * se_beta_2) |>
  group_by(network) |>
  summarize(coverage_beta_0 = mean(cov_b0, na.rm = TRUE),
            coverage_beta_1 = mean(cov_b1, na.rm = TRUE),
            n = n(), n_missing = sum(is.na(cov_b0))) |>
  print(width = Inf)

# tail -f $(ls -t s3n_se_*.out | grep -v test | head -1)
# Linking to GEOS 3.14.1, GDAL 3.12.1, PROJ 9.7.1; sf_use_s2() is TRUE
# 
# Attaching package: ‘Matrix’
# 
# The following objects are masked from ‘package:tidyr’:
#   
#   expand, pack, unpack
# 
# Found 950 S3N results files
# Running 950 replicates on 4 cores
# Saved bench_results//s3n_fixed_effect_se.rds
# 
# Calibration by network and nobs:
#   # A tibble: 19 × 9
#   network  nobs mean_se_b0 mc_sd_b0 ratio_b0 mean_se_b1 mc_sd_b1 ratio_b1
# <dbl> <dbl>      <dbl>    <dbl>    <dbl>      <dbl>    <dbl>    <dbl>
#   1       1   200     1.33     1.37      0.971   0.0121   0.0127      0.952
# 2       2   200     0.869    0.880     0.987   0.00690  0.00743     0.929
# 3       2  1000     0.449    0.469     0.957   0.00345  0.00348     0.992
# 4       3   200     0.993    1.15      0.865   0.00747  0.00870     0.858
# 5       3  1000     0.433    0.426     1.02    0.00316  0.00308     1.03 
# 6       4   100     0.756    0.687     1.10    0.00439  0.00420     1.05 
# 7       4   200     0.538    0.584     0.921   0.00321  0.00343     0.936
# 8       4   500     0.357    0.413     0.864   0.00216  0.00258     0.839
# 9       4  1000     0.257    0.269     0.956   0.00152  0.00168     0.904
# 10       4  5000     0.136    0.142     0.960   0.000782 0.000808    0.968
# 11       4 10000     0.107    0.105     1.02    0.000602 0.000607    0.992
# 12       5   200     0.352    0.386     0.910   0.00129  0.00138     0.937
# 13       5  1000     0.155    0.130     1.19    0.000564 0.000484    1.16 
# 14       6   100     0.461    0.453     1.02    0.00107  0.00106     1.01 
# 15       6   200     0.325    0.335     0.970   0.000831 0.000934    0.889
# 16       6   500     0.214    0.196     1.09    0.000571 0.000567    1.01 
# 17       6  1000     0.146    0.146     1.00    0.000382 0.000415    0.920
# 18       6  5000     0.0684   0.0669    1.02    0.000182 0.000180    1.01 
# 19       6 10000     0.0497   0.0531    0.936   0.000132 0.000145    0.910
# n_missing
# <int>
#   1         0
# 2         0
# 3         0
# 4         0
# 5         0
# 6         0
# 7         0
# 8         0
# 9         0
# 10         0
# 11         0
# 12         0
# 13         0
# 14         0
# 15         0
# 16         0
# 17         0
# 18         0
# 19         0
# 
# Coverage by network:
#   # A tibble: 6 × 5
#   network coverage_beta_0 coverage_beta_1     n n_missing
# <dbl>           <dbl>           <dbl> <int>     <int>
#   1       1           0.96            0.96     50         0
# 2       2           0.95            0.94    100         0
# 3       3           0.94            0.95    100         0
# 4       4           0.943           0.933   300         0
# 5       5           0.96            0.94    100         0
# 6       6           0.957           0.943   300         0
