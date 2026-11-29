# compute_SSN_SE.R -- run from S3N_paper on the cluster
#
# Refits each saved SSN benchmark model (same ssn_lm call as benchmark_SSN_one_rep)
# from its validateS3N/*.ssn folder, recovers the fixed-effect standard errors that
# were computed but not saved, then checks calibration and 95% CI coverage
#
# Usage:
# for test run:
# sbatch --mem=4G --time=00:30:00 --cpus-per-task=1 --output=ssn_se_test_%j.out compute_SSN_SE.sh test
# cat $(ls -t ssn_se_test_*.out | head -1)
# for full run:
# sbatch compute_SSN_SE.sh
# tail -f $(ls -t ssn_se_*.out | grep -v test | head -1)

library(tidyverse); library(SSN2); library(parallel)

sim_dir <- "bench_results/"
ssn_dir <- "validateS3N/"

# rebuild ssnparams from the saved results files
files <- list.files(sim_dir, pattern = "^SSN_results_network", full.names = TRUE)
ssnparams <- map_dfr(files, \(f) {
  load(f)
  p <- str_split_1(basename(f), "[_.]")
  tibble(network = parse_number(p[3]), nobs = parse_number(p[4]), rep = parse_number(p[5]),
         beta_1 = params[1], beta_2 = params[2],
         sigma_sq = params[3], tau_sq = params[4], lambda = params[5])
})
message("Found ", nrow(ssnparams), " SSN results files")

# refit one replicate and return its estimates and standard errors (errors propagate)
se_for_row <- function(k) {
  x  <- ssnparams[k, ]
  rp <- str_pad(x$rep, 2, pad = "0")
  path <- paste0(ssn_dir, "validateS3N_network", x$network, "_nobs", x$nobs, "_rep", rp, ".ssn")
  ssnobj <- ssn_import(path, overwrite = FALSE)
  ssn_mod <- ssn_lm(
    formula = DensityPer100m ~ Elevation,
    ssn.object = ssnobj,
    tailup_type = "exponential",
    taildown_type = "none",
    euclid_type = "none",
    additive = "afvArea",
    local = TRUE
  )
  fx <- coef(summary(ssn_mod))$fixed
  c(refit_beta_1 = fx[1, 1], refit_beta_2 = fx[2, 1],
    se_beta_1 = fx[1, 2], se_beta_2 = fx[2, 2])
}

# wrapper for the full run: report failures in the log and record NA
one_rep <- function(k) {
  x <- ssnparams[k, ]
  out <- tryCatch(se_for_row(k), error = \(e) {
    message("Row ", k, " (nw ", x$network, ", nobs ", x$nobs, ", rep ", x$rep, "): ",
            conditionMessage(e))
    c(refit_beta_1 = NA_real_, refit_beta_2 = NA_real_,
      se_beta_1 = NA_real_, se_beta_2 = NA_real_)
  })
  as_tibble(as.list(out))
}

# --- test mode: one Network 1 replicate ---
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0 && args[1] == "test") {
  k <- which(ssnparams$network == 1)[1]
  print(ssnparams[k, ])
  print(system.time(out <- se_for_row(k)))
  print(out)
  cat("Refit reproduces saved estimates? beta_0 diff =", out["refit_beta_1"] - ssnparams$beta_1[k],
      "  beta_1 diff =", out["refit_beta_2"] - ssnparams$beta_2[k], "\n")
  cat("SE(beta_0) =", out["se_beta_1"], "  (Network 1 SSN Monte Carlo SD for beta_0 is about 1.40)\n")
  cat("SE(beta_1) =", out["se_beta_2"], "  (Network 1 SSN Monte Carlo SD for beta_1 is about 0.0130)\n")
  quit(save = "no")
}

# --- run everything ---
ncores <- as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", "1"))
message("Running ", nrow(ssnparams), " replicates on ", ncores, " cores")
res <- mclapply(seq_len(nrow(ssnparams)), one_rep, mc.cores = ncores)
bad <- !map_lgl(res, is_tibble)          # a crashed worker returns an error object
if (any(bad)) message(sum(bad), " rows failed inside mclapply (possibly out of memory)")
res[bad] <- list(tibble(refit_beta_1 = NA_real_, refit_beta_2 = NA_real_,
                        se_beta_1 = NA_real_, se_beta_2 = NA_real_))
ssn_se <- bind_cols(ssnparams, bind_rows(res))
saveRDS(ssn_se, file.path(sim_dir, "ssn_fixed_effect_se.rds"))
message("Saved ", file.path(sim_dir, "ssn_fixed_effect_se.rds"))

# --- check that the refits reproduce the saved estimates ---
cat("\nLargest absolute difference between refit and saved estimates:\n")
ssn_se |>
  summarize(max_diff_b0 = max(abs(refit_beta_1 - beta_1), na.rm = TRUE),
            max_diff_b1 = max(abs(refit_beta_2 - beta_2), na.rm = TRUE)) |>
  print()

# --- calibration check: model SE vs. actual spread across replicates ---
cat("\nCalibration by network and nobs:\n")
ssn_se |>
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
ssn_se |>
  mutate(cov_b0 = abs(beta_1 - (-44)) < 1.96 * se_beta_1,
         cov_b1 = abs(beta_2 - 0.5)   < 1.96 * se_beta_2) |>
  group_by(network) |>
  summarize(coverage_beta_0 = mean(cov_b0, na.rm = TRUE),
            coverage_beta_1 = mean(cov_b1, na.rm = TRUE),
            n = n(), n_missing = sum(is.na(cov_b0))) |>
  print(width = Inf)
