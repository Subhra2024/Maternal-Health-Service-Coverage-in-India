# ==============================================================================
# SUB-NATIONAL MATERNAL HEALTH COVERAGE EVALUATION FRAMEWORK IN INDIA
# Revised Reproducible Analytical Pipeline (N = 34 Canonical States/UTs)
# Incorporates: Clinically Anchored HDEFA (lambda_C = 0.80), External Validation
# (SRS MMR & NFHS-5), and Private-Sector Reporting Flags
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. PACKAGE INITIALIZATION & GLOBAL SETTINGS
# ------------------------------------------------------------------------------
cat("\n=== [0] Initializing R Environment & Packages ===\n")

required_packages <- c(
  "readxl", "tidyverse", "sf", "spdep", "spatialreg", "plm",
  "psych", "dtw", "cluster", "gt", "patchwork", "viridis",
  "scales", "stringr"
)

new_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) {
  install.packages(new_packages, repos = "https://cloud.r-project.org")
}

suppressPackageStartupMessages(lapply(required_packages, library, character.only = TRUE))

theme_q1 <- function() {
  theme_minimal(base_size = 11, base_family = "sans") +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#E0E0E0", linewidth = 0.3),
      axis.title = element_text(face = "bold", size = 11, color = "#2C3E50"),
      axis.text = element_text(size = 9, color = "#333333"),
      legend.title = element_text(face = "bold", size = 10),
      legend.position = "bottom",
      plot.title = element_text(face = "bold", size = 12, hjust = 0, color = "#1A252C"),
      plot.subtitle = element_text(size = 9.5, face = "italic", color = "#555555"),
      strip.background = element_rect(fill = "#F4F6F7", color = NA),
      strip.text = element_text(face = "bold", size = 10, color = "#2C3E50"),
      plot.margin = margin(10, 14, 10, 10)
    )
}

set.seed(2026)

# Configuration parameters (explicitly documented for sensitivity & reproducibility)
cfg <- list(
  excel_path = "C:/Users/SUBHRAJIT SAHA/Downloads/Maternal Health service coverage in India.xlsx",
  external_csv_path = "C:/Users/SUBHRAJIT SAHA/Downloads/external_benchmarks.csv",
  target_n_units = 34L,
  eps = 1e-4,
  winsor_probs = c(0.99, 0.95, 0.975, 1.00),
  n_factors_M = 3,
  ridge_lambda = 1e-3,
  alpha_grid = seq(0, 1, by = 0.1),
  lambda_C = 0.80, # Clinical anchoring weight (0.80 clinical benchmark + 0.20 statistical)
  baseline_delta = c(ANC = 0.40, INC = 0.35, PNC = 0.25),
  delta_scenarios = list(
    Baseline = c(0.40, 0.35, 0.25),
    Equal_Weights = c(1/3, 1/3, 1/3),
    Higher_PNC = c(0.35, 0.35, 0.30),
    Higher_ANC = c(0.50, 0.30, 0.20)
  ),
  private_dominant_states = c("Kerala", "Delhi"),
  w_thresholds = c(0.30, 0.40, 0.50),
  phi_baseline = 0.50,
  k_candidates = 2:6,
  k_star = 4,
  n_boot = 200
)

# ------------------------------------------------------------------------------
# 1. PANEL DATASET INGESTION, MISSINGNESS AUDIT & DOMAIN PARTITIONING (N = 34)
# ------------------------------------------------------------------------------
cat("\n=== [1] Ingesting Excel Dataset, Missingness Audit & Domain Mapping ===\n")

states_34 <- c(
  "Andhra Pradesh", "Arunachal Pradesh", "Assam", "Bihar", "Chhattisgarh",
  "Goa", "Gujarat", "Haryana", "Himachal Pradesh", "Jharkhand", "Karnataka",
  "Kerala", "Madhya Pradesh", "Maharashtra", "Manipur", "Meghalaya", "Mizoram",
  "Nagaland", "Odisha", "Punjab", "Rajasthan", "Sikkim", "Tamil Nadu",
  "Telangana", "Tripura", "Uttar Pradesh", "Uttarakhand", "West Bengal",
  "A & N Islands", "Chandigarh", "D & N Haveli and Daman & Diu", "Delhi",
  "Jammu & Kashmir", "Puducherry"
)
stopifnot(length(states_34) == cfg$target_n_units)

zone_mapping <- data.frame(
  state = states_34,
  zone = c(
    "Southern", "Eastern_NE", "Eastern_NE", "Eastern_NE", "Central_Western",
    "Southern", "Central_Western", "Northern", "Northern", "Eastern_NE", "Southern",
    "Southern", "Central_Western", "Central_Western", "Eastern_NE", "Eastern_NE", "Eastern_NE",
    "Eastern_NE", "Eastern_NE", "Northern", "Northern", "Eastern_NE", "Southern",
    "Southern", "Eastern_NE", "Northern", "Northern", "Eastern_NE",
    "Southern", "Northern", "Central_Western", "Northern", "Northern", "Southern"
  ),
  stringsAsFactors = FALSE
)

indicator_dict <- data.frame(
  k = 1:15,
  code = paste0("K", 1:15),
  name = c(
    "Early ANC Reg (<=12 wks)",
    "4+ ANC Checkups",
    "Institutional Registration",
    "180 IFA Tablets",
    "Calcium Supplementation",
    "Deworming Medication",
    "Hemoglobin Assessment",
    "OGTT Diabetes Screening",
    "Syphilis Screening",
    "BP Monitoring",
    "Institutional Delivery Rate",
    "SBA Attended Births",
    "Obstetric Complications Management (HMIS reported)",
    "PNC Within 48 Hours",
    "Home PNC Visit Within 14 Days"
  ),
  domain = c(rep("ANC", 10), rep("INC", 3), rep("PNC", 2)),
  subdomain = c(rep("SD11", 3), rep("SD12", 3), rep("SD13", 4), rep("INC", 3), rep("PNC", 2)),
  stringsAsFactors = FALSE
)

clean_str <- function(x) {
  if (is.null(x)) return(character(0))
  x_str <- as.character(x)
  x_str[is.na(x_str)] <- ""
  x_str <- tolower(x_str)
  x_str <- gsub("&", "and", x_str, fixed = TRUE)
  x_str <- gsub("[^a-z0-9]", "", x_str)
  return(x_str)
}

canonical_clean <- clean_str(states_34)

match_canonical_state <- function(raw_s) {
  if (is.null(raw_s) || is.na(raw_s)) return(NA_character_)
  raw_s_chr <- trimws(as.character(raw_s))
  if (nchar(raw_s_chr) == 0 || toupper(raw_s_chr) == "NA") return(NA_character_)
  s_clean <- clean_str(raw_s_chr)
  if (nchar(s_clean) == 0) return(NA_character_)
  idx <- match(s_clean, canonical_clean)
  if (!is.na(idx)) return(states_34[idx])
  dists <- adist(s_clean, canonical_clean)
  best_idx <- which.min(dists)
  if (length(best_idx) == 0) return(NA_character_)
  return(states_34[best_idx])
}

if (!file.exists(cfg$excel_path)) {
  stop(sprintf("\nCRITICAL ERROR: Dataset file not found at:\n'%s'\nExecution halted.", cfg$excel_path))
}

raw_excel <- read_excel(cfg$excel_path)
orig_cols <- colnames(raw_excel)
norm_cols <- tolower(trimws(orig_cols))

state_col_idx <- grep("state|ut|district|region", norm_cols)[1]
if (is.na(state_col_idx)) state_col_idx <- 1
state_col_name <- orig_cols[state_col_idx]

fy_col_idx <- grep("fy|year|time|period", norm_cols)[1]
if (is.na(fy_col_idx)) fy_col_idx <- 2
fy_col_name <- orig_cols[fy_col_idx]

raw_df <- raw_excel %>%
  rename(state_raw = !!sym(state_col_name), fy_raw = !!sym(fy_col_name)) %>%
  mutate(
    state = vapply(state_raw, match_canonical_state, FUN.VALUE = character(1)),
    fy = as.character(fy_raw)
  )

k_cols <- grep("^k[0-9]+$", norm_cols, value = TRUE)
if (length(k_cols) >= 15) {
  for (i in 1:15) {
    target_col <- orig_cols[grep(paste0("^", k_cols[i], "$"), norm_cols)[1]]
    raw_df[[paste0("K", i)]] <- as.numeric(raw_df[[target_col]])
  }
} else {
  num_cols <- names(raw_df)[sapply(raw_df, is.numeric)]
  num_cols <- setdiff(num_cols, c("state_raw", "fy_raw"))
  if (length(num_cols) < 15) {
    non_id_cols <- setdiff(names(raw_excel), c(state_col_name, fy_col_name))
    num_cols <- non_id_cols[1:15]
  }
  for (i in 1:15) {
    raw_df[[paste0("K", i)]] <- as.numeric(raw_df[[num_cols[i]]])
  }
}

extra_cols <- setdiff(names(raw_excel), c(state_col_name, fy_col_name, paste0("K", 1:15)))

# Ensure all 34 canonical units are represented across periods without accidental drops
panel_df <- raw_df %>%
  filter(!is.na(state), !is.na(fy), nzchar(trimws(fy))) %>%
  distinct(state, fy, .keep_all = TRUE)

all_fys <- sort(unique(panel_df$fy))
complete_grid <- tidyr::expand_grid(state = states_34, fy = all_fys)

panel_df <- complete_grid %>%
  left_join(panel_df, by = c("state", "fy")) %>%
  left_join(zone_mapping, by = "state") %>%
  mutate(
    year_id = as.numeric(factor(fy, levels = all_fys)),
    state_id = as.numeric(factor(state, levels = states_34))
  ) %>%
  arrange(state_id, year_id)

k_vars <- paste0("K", 1:15)
total_cells <- nrow(panel_df) * length(k_vars)
missing_total <- sum(is.na(as.matrix(panel_df[, k_vars])))
non_missing_total <- total_cells - missing_total

missing_by_year <- panel_df %>%
  group_by(fy) %>%
  summarise(
    n_units = n(),
    total_indicator_cells = n() * length(k_vars),
    missing_cells = sum(is.na(across(all_of(k_vars)))),
    missing_pct = round(100 * missing_cells / total_indicator_cells, 2),
    .groups = "drop"
  )

missing_by_indicator <- panel_df %>%
  summarise(across(all_of(k_vars), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "code", values_to = "missing_count") %>%
  mutate(
    total_obs = nrow(panel_df),
    missing_pct = round(100 * missing_count / pmax(total_obs, 1), 2)
  ) %>%
  left_join(indicator_dict, by = "code")

cat(sprintf("-> Panel Loaded: N = %d States/UTs, T = %d Periods (%s), P = 15 Indicators (Total cells = %d).\n",
            length(unique(panel_df$state)),
            length(unique(panel_df$fy)),
            paste(unique(panel_df$fy), collapse = ", "),
            total_cells))
cat(sprintf("-> Missingness Audit: %d missing out of %d cells (%.2f%%); %d non-missing cells.\n",
            missing_total, total_cells, 100 * missing_total / max(total_cells, 1), non_missing_total))

print(gt(missing_by_year) %>% tab_header(title = "Table A1: Indicator Missingness by Financial Year"))
print(gt(missing_by_indicator %>% select(code, name, domain, missing_count, total_obs, missing_pct)) %>%
        tab_header(title = "Table A2: Indicator-Level Missingness Across Panel"))

# ------------------------------------------------------------------------------
# 2. BOUNDED METRIC TRANSFORMATION & PRE/POST DIAGNOSTICS
# ------------------------------------------------------------------------------
cat("\n=== [2] Bounded Metric Transformation & Boundary Diagnostics ===\n")

raw_mat <- as.matrix(panel_df[, k_vars])
overrun_mask <- !is.na(raw_mat) & (raw_mat > 100)
cat(sprintf("-> Raw Overruns (>100%%): %d of %d non-missing observations (%.2f%%); max = %.2f%%.\n",
            sum(overrun_mask), sum(!is.na(raw_mat)),
            100 * sum(overrun_mask) / max(sum(!is.na(raw_mat)), 1),
            max(raw_mat, na.rm = TRUE)))

p99_vec <- apply(raw_mat, 2, function(x) quantile(x, probs = 0.99, na.rm = TRUE, names = FALSE))
wins_99_mat <- sweep(raw_mat, 2, p99_vec, FUN = function(x, cap) ifelse(is.na(x), NA_real_, pmin(x, cap)))

boundary_summary <- data.frame(
  Stage = c("Raw HMIS (%) [Unbounded]", "Post P99 Winsorization (%)"),
  Mean = c(mean(raw_mat, na.rm = TRUE), mean(wins_99_mat, na.rm = TRUE)),
  SD = c(sd(raw_mat, na.rm = TRUE), sd(wins_99_mat, na.rm = TRUE)),
  Median = c(median(raw_mat, na.rm = TRUE), median(wins_99_mat, na.rm = TRUE)),
  IQR = c(IQR(raw_mat, na.rm = TRUE), IQR(wins_99_mat, na.rm = TRUE)),
  Min = c(min(raw_mat, na.rm = TRUE), min(wins_99_mat, na.rm = TRUE)),
  Max = c(max(raw_mat, na.rm = TRUE), max(wins_99_mat, na.rm = TRUE)),
  Over_100_Count = c(sum(raw_mat > 100, na.rm = TRUE), sum(wins_99_mat > 100, na.rm = TRUE))
)

print(gt(boundary_summary) %>%
        tab_header(title = "Table A3: Pre- vs Post-P99 Winsorization Distributional Summary") %>%
        fmt_number(columns = c(Mean, SD, Median, IQR, Min, Max), decimals = 2))

cap_sens_tbl <- map_dfr(cfg$winsor_probs, function(q_prob) {
  caps <- apply(raw_mat, 2, function(x) quantile(x, probs = q_prob, na.rm = TRUE, names = FALSE))
  w_mat <- sweep(raw_mat, 2, caps, FUN = function(x, cap) ifelse(is.na(x), NA_real_, pmin(x, cap)))
  data.frame(
    Quantile_Cap = sprintf("P%.1f", q_prob * 100),
    Mean = mean(w_mat, na.rm = TRUE),
    SD = sd(w_mat, na.rm = TRUE),
    Max = max(w_mat, na.rm = TRUE),
    Share_Above_100_Pct = 100 * mean(w_mat > 100, na.rm = TRUE)
  )
})
print(gt(cap_sens_tbl) %>%
        tab_header(title = "Table A4: Upper-Tail Capping Sensitivity Across Quantiles") %>%
        fmt_number(columns = c(Mean, SD, Max, Share_Above_100_Pct), decimals = 2))

transformed_df <- panel_df
eps <- cfg$eps

for (k in 1:15) {
  col_name <- paste0("K", k)
  raw_x <- transformed_df[[col_name]]
  p99_k <- p99_vec[k]
  x_wins <- pmin(raw_x, p99_k)
  x_tilde <- eps + (1 - 2 * eps) * (x_wins / 100)
  x_tilde <- pmax(eps, pmin(1 - eps, x_tilde))
  z_k <- log(x_tilde / (1 - x_tilde))
  transformed_df[[paste0("tilde_K", k)]] <- x_tilde
  transformed_df[[paste0("z_K", k)]] <- z_k
}

df_p1_pre <- panel_df %>%
  pivot_longer(cols = all_of(k_vars), names_to = "indicator", values_to = "value") %>%
  select(state, fy, indicator, value) %>%
  mutate(Stage = "1. Raw HMIS Indicators (%)")

df_p1_post <- transformed_df %>%
  select(state, fy, starts_with("tilde_K")) %>%
  pivot_longer(cols = starts_with("tilde_K"), names_to = "indicator", values_to = "value") %>%
  mutate(
    indicator = gsub("tilde_", "", indicator),
    value = value * 100,
    Stage = "2. Regularized Proportions (%)"
  ) %>%
  select(state, fy, indicator, value, Stage)

p1 <- bind_rows(df_p1_pre, df_p1_post) %>%
  ggplot(aes(x = value, fill = Stage)) +
  geom_density(alpha = 0.65, color = "black", linewidth = 0.4, na.rm = TRUE) +
  geom_vline(xintercept = 100, linetype = "dashed", color = "#C0392B", linewidth = 0.8) +
  facet_wrap(~Stage, scales = "free_y", ncol = 1) +
  scale_fill_manual(values = c("#E74C3C", "#2ECC71")) +
  labs(
    title = "Boundary Overrun Mitigation via Regularized Scaling",
    subtitle = "Correction of Upper-Bound Distortions Across Sub-National Units (N = 34)",
    x = "Indicator Coverage (%)",
    y = "Density"
  ) +
  theme_q1() +
  theme(legend.position = "none")

ggsave("Figure1_Metric_Transformation.png", plot = p1, width = 9, height = 6, dpi = 300)

# ------------------------------------------------------------------------------
# 3. STAGE 1: CLINICALLY ANCHORED HDEFA COMPOSITE INDEXING & SENSITIVITY
# ------------------------------------------------------------------------------
cat("\n=== [3] Stage 1: Clinically Anchored HDEFA Composite Indexing ===\n")

N_total <- nrow(transformed_df)
z_matrix <- as.matrix(transformed_df[, paste0("z_K", 1:15)])
tilde_matrix <- as.matrix(transformed_df[, paste0("tilde_K", 1:15)])

z_matrix_clean <- apply(z_matrix, 2, function(x) {
  if (any(is.na(x))) x[is.na(x)] <- median(x, na.rm = TRUE)
  return(x)
})
tilde_matrix_clean <- apply(tilde_matrix, 2, function(x) {
  if (any(is.na(x))) x[is.na(x)] <- median(x, na.rm = TRUE)
  return(x)
})

# 3a. Statistical Shannon Entropy Weights (w_E)
p_itk <- apply(tilde_matrix_clean, 2, function(col) col / sum(col))
E_k <- apply(p_itk, 2, function(p) -(1 / log(max(N_total, 2))) * sum(p * log(p + eps)))
w_E <- (1 - E_k) / sum(1 - E_k)

# 3b. Statistical Factor Weights (w_F)
M_fac <- min(cfg$n_factors_M, ncol(z_matrix_clean) - 1)
fa_fit <- tryCatch({
  psych::fa(z_matrix_clean, nfactors = M_fac, rotate = "varimax", fm = "minres")
}, error = function(e) {
  psych::principal(z_matrix_clean, nfactors = M_fac, rotate = "varimax")
})

loadings_mat <- as.matrix(fa_fit$loadings)[1:15, 1:M_fac, drop = FALSE]
loadings_sq <- loadings_mat^2

if (!is.null(fa_fit$Vaccounted) && "Proportion Var" %in% rownames(fa_fit$Vaccounted)) {
  factor_vars <- as.numeric(fa_fit$Vaccounted["Proportion Var", 1:M_fac])
} else if (!is.null(fa_fit$Vaccounted) && nrow(fa_fit$Vaccounted) >= 2) {
  factor_vars <- as.numeric(fa_fit$Vaccounted[2, 1:M_fac])
} else {
  factor_vars <- rep(1 / M_fac, M_fac)
}
factor_vars <- factor_vars / sum(factor_vars)

w_F_raw <- as.numeric(loadings_sq %*% factor_vars)
w_F <- w_F_raw / sum(w_F_raw)

cov_emp <- cov(z_matrix_clean)
cond_num_emp <- kappa(cov_emp, exact = TRUE)
cov_ridge <- (1 - cfg$ridge_lambda) * cov_emp + cfg$ridge_lambda * diag(diag(cov_emp))
cond_num_ridge <- kappa(cov_ridge, exact = TRUE)

cat(sprintf("-> Factor Count M = %d | Covariance Condition Number: Raw = %.2f, Ridge-Regularized = %.2f.\n",
            M_fac, cond_num_emp, cond_num_ridge))

compute_alpha_star <- function(cov_mat, w_e_vec, w_f_vec) {
  p_dim <- nrow(cov_mat)
  inv_cov <- solve(cov_mat + diag(eps, p_dim))
  ones_v <- rep(1, p_dim)
  denom_v <- as.numeric(t(ones_v) %*% inv_cov %*% ones_v)
  target_w <- as.numeric((inv_cov %*% ones_v) / denom_v)
  
  loss_fn <- function(a) {
    w_a <- a * w_e_vec + (1 - a) * w_f_vec
    sum((w_a - target_w)^2)
  }
  opt_out <- optim(0.5, loss_fn, method = "L-BFGS-B", lower = 0, upper = 1)
  list(alpha = opt_out$par, loss = opt_out$value, target = target_w)
}

opt_emp <- compute_alpha_star(cov_emp, w_E, w_F)
opt_ridge <- compute_alpha_star(cov_ridge, w_E, w_F)

alpha_opt <- opt_emp$alpha
omega_stat <- as.numeric(alpha_opt * w_E + (1 - alpha_opt) * w_F)
omega_stat <- omega_stat / sum(omega_stat)

# 3c. Domain-Balanced RMNCH+A Clinical Benchmark Weights (w_C) & Unified Weights (omega_star)
# Distributes domain elasticities (0.40 ANC / 10, 0.35 INC / 3, 0.25 PNC / 2)
w_C <- c(
  rep(cfg$baseline_delta["ANC"] / 10, 10),
  rep(cfg$baseline_delta["INC"] / 3, 3),
  rep(cfg$baseline_delta["PNC"] / 2, 2)
)
w_C <- w_C / sum(w_C)

omega_star <- (1 - cfg$lambda_C) * omega_stat + cfg$lambda_C * w_C
omega_star <- omega_star / sum(omega_star)

cat(sprintf("-> Optimal alpha* (Empirical Cov) = %.4f (loss = %.6f); alpha* (Ridge Cov) = %.4f.\n",
            alpha_opt, opt_emp$loss, opt_ridge$alpha))
cat(sprintf("-> Clinical Anchoring applied: lambda_C = %.2f | OGTT (K8) = %.4f | SBA (K12) = %.4f | ObsComp (K13) = %.4f.\n",
            cfg$lambda_C, omega_star[8], omega_star[12], omega_star[13]))

alpha_grid_tbl <- map_dfr(cfg$alpha_grid, function(a_val) {
  w_grid <- a_val * w_E + (1 - a_val) * w_F
  w_grid <- w_grid / sum(w_grid)
  data.frame(
    alpha = round(a_val, 2),
    r_s_vs_baseline_stat = cor(w_grid, omega_stat, method = "spearman"),
    l2_diff_vs_baseline_stat = sqrt(sum((w_grid - omega_stat)^2))
  )
})
print(gt(alpha_grid_tbl) %>%
        tab_header(title = "Table A5: Statistical Weight Vector Sensitivity Across alpha Grid") %>%
        fmt_number(columns = c(r_s_vs_baseline_stat, l2_diff_vs_baseline_stat), decimals = 4))

table_1_df <- indicator_dict %>%
  mutate(
    Entropy_Weight = round(w_E, 4),
    Factor_Weight = round(w_F, 4),
    Clinical_Benchmark = round(w_C, 4),
    Unified_Weight = round(omega_star, 4)
  )

print(gt(table_1_df) %>%
        tab_header(
          title = "Table 1: HDEFA Statistical and Domain-Balanced Clinical Benchmark Weight Allocation",
          subtitle = sprintf("alpha* = %.4f | Clinical Anchoring lambda_C = %.2f", alpha_opt, cfg$lambda_C)
        ) %>%
        cols_label(code = "Code", name = "Indicator Description", domain = "Domain"))

calc_rollup <- function(df_tilde, weights, delta_vec = cfg$baseline_delta) {
  delta_vec <- as.numeric(delta_vec) / sum(as.numeric(delta_vec))
  n <- nrow(df_tilde)
  anc_v <- numeric(n)
  inc_v <- numeric(n)
  pnc_v <- numeric(n)
  mhsci_v <- numeric(n)
  
  for (i in 1:n) {
    x <- df_tilde[i, ]
    sdi_11 <- prod(x[1:3]^(weights[1:3] / sum(weights[1:3])))
    sdi_12 <- prod(x[4:6]^(weights[4:6] / sum(weights[4:6])))
    sdi_13 <- prod(x[7:10]^(weights[7:10] / sum(weights[7:10])))
    
    di_anc <- (sdi_11^(1/3)) * (sdi_12^(1/3)) * (sdi_13^(1/3))
    di_inc <- prod(x[11:13]^(weights[11:13] / sum(weights[11:13])))
    di_pnc <- prod(x[14:15]^(weights[14:15] / sum(weights[14:15])))
    
    mhsci <- (di_anc^delta_vec[1]) * (di_inc^delta_vec[2]) * (di_pnc^delta_vec[3]) * 100
    
    anc_v[i] <- di_anc * 100
    inc_v[i] <- di_inc * 100
    pnc_v[i] <- di_pnc * 100
    mhsci_v[i] <- mhsci
  }
  data.frame(DI_ANC = anc_v, DI_INC = inc_v, DI_PNC = pnc_v, MHSCI = mhsci_v)
}

base_rollup <- calc_rollup(tilde_matrix_clean, omega_star, cfg$baseline_delta)
transformed_df <- transformed_df %>%
  select(-any_of(c("DI_ANC", "DI_INC", "DI_PNC", "MHSCI"))) %>%
  bind_cols(base_rollup)

delta_sens_tbl <- imap_dfr(cfg$delta_scenarios, function(d_vec, scen_name) {
  alt_mhsci <- calc_rollup(tilde_matrix_clean, omega_star, d_vec)$MHSCI
  err_vec <- alt_mhsci - base_rollup$MHSCI
  data.frame(
    Scenario = scen_name,
    Elasticities = paste(round(d_vec / sum(d_vec), 3), collapse = ", "),
    Spearman_rs = cor(alt_mhsci, base_rollup$MHSCI, method = "spearman"),
    MAE = mean(abs(err_vec)),
    RMSE = sqrt(mean(err_vec^2))
  )
})
print(gt(delta_sens_tbl) %>%
        tab_header(title = "Table 2: Domain Elasticity Sensitivity Benchmark") %>%
        fmt_number(columns = c(Spearman_rs, MAE, RMSE), decimals = 4))

w_EW <- rep(1 / 15, 15)
pca_fit <- prcomp(tilde_matrix_clean, scale. = TRUE)
pca_var <- pca_fit$sdev^2 / sum(pca_fit$sdev^2)
w_PCA_raw <- rowSums(abs(pca_fit$rotation[, 1:M_fac]) %*% diag(pca_var[1:M_fac]))
w_PCA <- w_PCA_raw / sum(w_PCA_raw)

robust_df <- data.frame(
  HDEFA_Anchored = base_rollup$MHSCI,
  HDEFA_Pure_Stat = calc_rollup(tilde_matrix_clean, omega_stat, cfg$baseline_delta)$MHSCI,
  Clinical_Benchmark = calc_rollup(tilde_matrix_clean, w_C, cfg$baseline_delta)$MHSCI,
  Equal_Weights = calc_rollup(tilde_matrix_clean, w_EW, cfg$baseline_delta)$MHSCI,
  PCA = calc_rollup(tilde_matrix_clean, w_PCA, cfg$baseline_delta)$MHSCI,
  Shannon_Entropy = calc_rollup(tilde_matrix_clean, w_E, cfg$baseline_delta)$MHSCI
)

spearman_matrix <- cor(robust_df, method = "spearman")
table_8_df <- as.data.frame(spearman_matrix) %>%
  rownames_to_column(var = "Weighting Scheme") %>%
  mutate(across(where(is.numeric), ~ round(., 4)))

print(gt(table_8_df) %>%
        tab_header(title = "Table 8: Weighting Scheme Robustness Matrix (Spearman Rank Correlations)"))

p2 <- transformed_df %>%
  filter(!is.na(state), !is.na(fy), !is.na(MHSCI)) %>%
  ggplot(aes(x = fy, y = reorder(state, MHSCI, FUN = mean, na.rm = TRUE), fill = MHSCI)) +
  geom_tile(color = "white", linewidth = 0.3) +
  scale_fill_viridis_c(option = "magma", name = "MHSCI Score") +
  labs(
    title = "Sub-National Maternal Health Service Coverage Index (MHSCI)",
    subtitle = sprintf("Clinically Anchored Geometric Composite (lambda_C = %.2f, N = 34)", cfg$lambda_C),
    x = "Financial Year", y = "State / Union Territory"
  ) +
  theme_q1()

ggsave("Figure2_MHSCI_Heatmap.png", plot = p2, width = 8, height = 10, dpi = 300)

# ------------------------------------------------------------------------------
# 3B. EXTERNAL CRITERION VALIDATION (SRS MMR & NFHS-5 BENCHMARKS)
# ------------------------------------------------------------------------------
cat("\n=== [3B] External Criterion Validation Against SRS MMR & NFHS-5 ===\n")

latest_fy <- max(transformed_df$fy, na.rm = TRUE)
df_latest_mhsci <- transformed_df %>%
  filter(fy == latest_fy) %>%
  distinct(state, .keep_all = TRUE) %>%
  select(state, MHSCI, DI_ANC, DI_INC, DI_PNC)

if (file.exists(cfg$external_csv_path)) {
  ext_df <- read.csv(cfg$external_csv_path, stringsAsFactors = FALSE) %>%
    mutate(state = vapply(State, match_canonical_state, FUN.VALUE = character(1))) %>%
    inner_join(df_latest_mhsci, by = "state")
  
  ext_benchmarks <- list(
    "SRS Maternal Mortality Ratio (MMR, 2018--2020)" = "SRS_MMR",
    "NFHS-5: >=4 Antenatal Care Visits (%)" = "NFHS5_ANC4",
    "NFHS-5: Institutional Delivery Rate (%)" = "NFHS5_InstDel",
    "NFHS-5: Postnatal Care Within 48 Hours (%)" = "NFHS5_PNC48"
  )
  
  ext_val_tbl <- imap_dfr(ext_benchmarks, function(col_name, label_name) {
    if (!(col_name %in% names(ext_df))) return(NULL)
    sub_df <- ext_df %>% select(MHSCI, val = all_of(col_name)) %>% drop_na()
    if (nrow(sub_df) < 3) return(NULL)
    sp_test <- suppressWarnings(cor.test(sub_df$MHSCI, sub_df$val, method = "spearman"))
    pe_test <- cor.test(sub_df$MHSCI, sub_df$val, method = "pearson")
    data.frame(
      External_Benchmark = label_name,
      Matched_States = nrow(sub_df),
      Spearman_rs = as.numeric(sp_test$estimate),
      Pearson_r = as.numeric(pe_test$estimate),
      p_value = as.numeric(sp_test$p.value),
      stringsAsFactors = FALSE
    )
  })
  
  if (nrow(ext_val_tbl) > 0) {
    print(gt(ext_val_tbl) %>%
            tab_header(title = "Table 9: External Criterion Validity Against SRS MMR & NFHS-5") %>%
            fmt_number(columns = c(Spearman_rs, Pearson_r, p_value), decimals = 4))
  }
} else {
  cat(sprintf("-> External benchmark CSV not found at '%s'.\n", cfg$external_csv_path))
  cat("-> To run external validation, provide a CSV with columns: State, SRS_MMR, NFHS5_ANC4, NFHS5_InstDel, NFHS5_PNC48.\n")
}

# ------------------------------------------------------------------------------
# 4. STAGE 2: SPATIAL WEIGHT MATRIX, CONNECTIVITY & SPATIAL MODELS (N = 34)
# ------------------------------------------------------------------------------
cat("\n=== [4] Stage 2: Spatial Connectivity Diagnostics, Moran's I & Spatial Models ===\n")

real_centroids <- data.frame(
  state = states_34,
  x = c(79.7400, 94.7278, 92.9376, 85.3131, 81.8661, 74.1240, 71.1924, 76.0856, 77.1734, 85.2799, 75.7139, 76.2711, 78.6569, 75.7139, 93.9063, 91.3662, 92.9376, 94.5624, 84.8034, 75.3412, 74.2179, 88.5122, 78.6569, 79.0193, 91.9882, 80.9462, 79.0193, 87.8550, 92.6586, 76.7794, 72.8397, 77.1025, 74.7973, 79.8083),
  y = c(15.9129, 28.2180, 26.2006, 25.0961, 21.2787, 15.2993, 22.2587, 29.0588, 31.1048, 23.6102, 15.3173, 10.8505, 22.9734, 19.7515, 24.6637, 25.4670, 23.1645, 26.1584, 20.9517, 31.1471, 27.0238, 27.5330, 11.1271, 18.1124, 23.7451, 26.8467, 30.0668, 22.9868, 11.7401, 30.7333, 20.3974, 28.7041, 33.7782, 11.9416),
  stringsAsFactors = FALSE
)
stopifnot(nrow(real_centroids) == cfg$target_n_units)

df_latest <- transformed_df %>%
  filter(fy == latest_fy) %>%
  distinct(state, .keep_all = TRUE) %>%
  mutate(MHSCI = ifelse(is.na(MHSCI), median(transformed_df$MHSCI, na.rm = TRUE), MHSCI))

coords <- real_centroids %>%
  filter(state %in% states_34) %>%
  arrange(match(state, states_34))

df_latest <- df_latest %>%
  filter(state %in% coords$state) %>%
  arrange(match(state, coords$state))

cat(sprintf("-> Spatial cross-section (%s) units: N = %d (target N = %d).\n",
            latest_fy, nrow(df_latest), cfg$target_n_units))

dist_mat <- as.matrix(dist(coords[, c("x", "y")]))
diag(dist_mat) <- Inf

build_spatial_listw <- function(d_mat, pct_thresh, phi_val = 0.5, binary_only = FALSE, force_connect = TRUE) {
  d_cut <- quantile(d_mat[is.finite(d_mat)], probs = pct_thresh, names = FALSE)
  adj <- ifelse(d_mat <= d_cut, 1, 0)
  diag(adj) <- 0
  raw_deg <- rowSums(adj)
  isolated_before <- sum(raw_deg == 0)
  
  if (force_connect) {
    for (i in seq_len(nrow(adj))) {
      if (sum(adj[i, ]) == 0) {
        nn_idx <- order(d_mat[i, ])[1]
        adj[i, nn_idx] <- 1
        adj[nn_idx, i] <- 1
      }
    }
  }
  
  if (binary_only) {
    w_star <- adj
  } else {
    inv_d2 <- ifelse(adj == 1, pmax(d_mat, 1e-6)^(-2), 0)
    w_star <- phi_val * adj + (1 - phi_val) * inv_d2
  }
  
  rs <- rowSums(w_star)
  rs[rs == 0] <- 1
  w_norm <- w_star / rs
  lw <- mat2listw(w_norm, style = "W", zero.policy = TRUE)
  
  list(
    listw = lw,
    w_mat = w_norm,
    threshold_val = d_cut,
    isolated_before_link = isolated_before,
    avg_neighbors_after = mean(rowSums(adj)),
    min_neighbors_after = min(rowSums(adj)),
    max_neighbors_after = max(rowSums(adj))
  )
}

spec_list <- list(
  "Hybrid W (40th pct, phi=0.5, Baseline)" = build_spatial_listw(dist_mat, 0.40, 0.50, FALSE, TRUE),
  "Hybrid W (30th pct, phi=0.5)"            = build_spatial_listw(dist_mat, 0.30, 0.50, FALSE, TRUE),
  "Hybrid W (50th pct, phi=0.5)"            = build_spatial_listw(dist_mat, 0.50, 0.50, FALSE, TRUE),
  "Thresholded Binary (40th pct)"           = build_spatial_listw(dist_mat, 0.40, 1.00, TRUE,  TRUE),
  "Pure Inverse Distance Squared"           = {
    inv_all <- pmax(dist_mat, 1e-6)^(-2)
    diag(inv_all) <- 0
    w_all <- inv_all / rowSums(inv_all)
    list(
      listw = mat2listw(w_all, style = "W", zero.policy = TRUE),
      w_mat = w_all,
      threshold_val = Inf,
      isolated_before_link = 0L,
      avg_neighbors_after = ncol(dist_mat) - 1,
      min_neighbors_after = ncol(dist_mat) - 1,
      max_neighbors_after = ncol(dist_mat) - 1
    )
  }
)

moran_bench_tbl <- imap_dfr(spec_list, function(sp_obj, sp_name) {
  mt <- moran.test(df_latest$MHSCI, sp_obj$listw, zero.policy = TRUE)
  data.frame(
    Specification = sp_name,
    Morans_I = as.numeric(mt$estimate["Moran I statistic"]),
    p_value = as.numeric(mt$p.value),
    Isolated_Pre_Link = sp_obj$isolated_before_link,
    Avg_Neighbors = round(sp_obj$avg_neighbors_after, 2),
    Degree_Range = sprintf("%d-%d", sp_obj$min_neighbors_after, sp_obj$max_neighbors_after)
  )
})

print(gt(moran_bench_tbl) %>%
        tab_header(title = "Table A6: Spatial Weight Matrix Connectivity & Moran's I Benchmarks") %>%
        fmt_number(columns = Morans_I, decimals = 4) %>%
        fmt_number(columns = p_value, decimals = 5))

listw_obj <- spec_list[["Hybrid W (40th pct, phi=0.5, Baseline)"]]$listw
moran_res <- moran.test(df_latest$MHSCI, listw_obj, zero.policy = TRUE)

local_m <- localmoran(df_latest$MHSCI, listw_obj, zero.policy = TRUE)
df_latest$lisa_p <- local_m[, 5]
scale_y <- as.numeric(scale(df_latest$MHSCI))
scale_wy <- as.numeric(scale(lag.listw(listw_obj, df_latest$MHSCI, zero.policy = TRUE)))

df_latest$quadrant <- case_when(
  scale_y > 0 & scale_wy > 0 ~ "High-High (Hotspot)",
  scale_y < 0 & scale_wy < 0 ~ "Low-Low (Coldspot)",
  scale_y < 0 & scale_wy > 0 ~ "Low-High Outlier",
  scale_y > 0 & scale_wy < 0 ~ "High-Low Outlier"
)
df_latest$quadrant <- ifelse(df_latest$lisa_p > 0.10, "Not Significant", df_latest$quadrant)

df_spatial <- df_latest

compare_lr_models <- function(mod_alt, mod_null) {
  ll_alt <- as.numeric(logLik(mod_alt))
  ll_null <- as.numeric(logLik(mod_null))
  df_diff <- max(1L, as.integer(attr(logLik(mod_alt), "df") - attr(logLik(mod_null), "df")))
  lr_stat <- max(0, 2 * (ll_alt - ll_null))
  lr_pval <- pchisq(lr_stat, df = df_diff, lower.tail = FALSE)
  list(statistic = lr_stat, df = df_diff, p.value = lr_pval)
}

candidate_covs <- intersect(extra_cols, names(df_spatial))
numeric_covs <- candidate_covs[sapply(df_spatial[, candidate_covs, drop = FALSE], is.numeric)]

diag_rows <- list()

if (length(numeric_covs) > 0) {
  cat(sprintf("-> External numeric covariates detected in data: %s\n", paste(numeric_covs, collapse = ", ")))
  rhs_formula <- as.formula(paste("log(MHSCI) ~", paste(numeric_covs, collapse = " + ")))
  sar_mod <- spatialreg::lagsarlm(rhs_formula, data = df_spatial, listw = listw_obj, zero.policy = TRUE)
  sem_mod <- spatialreg::errorsarlm(rhs_formula, data = df_spatial, listw = listw_obj, zero.policy = TRUE)
  sdm_mod <- spatialreg::lagsarlm(rhs_formula, data = df_spatial, listw = listw_obj, Durbin = TRUE, zero.policy = TRUE)
  lr_sar_sdm <- compare_lr_models(sdm_mod, sar_mod)
  lr_sem_sdm <- compare_lr_models(sdm_mod, sem_mod)
  sp_fit <- sdm_mod
  
  diag_rows[[length(diag_rows) + 1]] <- data.frame(
    Test = "LR Test: SAR vs SDM",
    Statistic = sprintf("%.4f (df = %d)", lr_sar_sdm$statistic, lr_sar_sdm$df),
    p_value = sprintf("%.4f", lr_sar_sdm$p.value),
    stringsAsFactors = FALSE
  )
  diag_rows[[length(diag_rows) + 1]] <- data.frame(
    Test = "LR Test: SEM vs SDM",
    Statistic = sprintf("%.4f (df = %d)", lr_sem_sdm$statistic, lr_sem_sdm$df),
    p_value = sprintf("%.4f", lr_sem_sdm$p.value),
    stringsAsFactors = FALSE
  )
} else {
  cat("-> No external socio-economic/health covariates found in Excel; fitting Zone-controlled SAR & intercept-only SAR.\n")
  sar_zone <- tryCatch(
    spatialreg::lagsarlm(log(MHSCI) ~ factor(zone), data = df_spatial, listw = listw_obj, zero.policy = TRUE),
    error = function(e) NULL
  )
  sar_null <- spatialreg::lagsarlm(log(MHSCI) ~ 1, data = df_spatial, listw = listw_obj, zero.policy = TRUE)
  
  if (!is.null(sar_zone)) {
    lr_zone_test <- compare_lr_models(sar_zone, sar_null)
    sp_fit <- sar_zone
    diag_rows[[length(diag_rows) + 1]] <- data.frame(
      Test = "LR Test: Zone SAR vs Null SAR",
      Statistic = sprintf("%.4f (df = %d)", lr_zone_test$statistic, lr_zone_test$df),
      p_value = sprintf("%.4f", lr_zone_test$p.value),
      stringsAsFactors = FALSE
    )
  } else {
    sp_fit <- sar_null
  }
  
  wald_rho <- (sp_fit$rho / sp_fit$rho.se)^2
  wald_rho_p <- pchisq(wald_rho, df = 1, lower.tail = FALSE)
  diag_rows[[length(diag_rows) + 1]] <- data.frame(
    Test = "Wald Test on Spatial Lag (rho)",
    Statistic = sprintf("chi2 = %.4f (df = 1)", wald_rho),
    p_value = sprintf("%.5f", wald_rho_p),
    stringsAsFactors = FALSE
  )
}

table_6_diag_df <- bind_rows(diag_rows)
print(gt(table_6_diag_df) %>%
        tab_header(title = "Table 6b: Spatial Specification & Autocorrelation Tests"))

rho_val <- as.numeric(sp_fit$rho)
rho_se <- as.numeric(sp_fit$rho.se)
rho_z <- rho_val / rho_se
rho_p <- 2 * pnorm(abs(rho_z), lower.tail = FALSE)

sdm_impacts <- tryCatch(impacts(sp_fit, listw = listw_obj, R = 500), error = function(e) NULL)
if (!is.null(sdm_impacts) && !is.null(sdm_impacts$res)) {
  var_names <- names(sdm_impacts$res$direct)
  if (is.null(var_names)) var_names <- paste0("Term_", seq_along(sdm_impacts$res$direct))
  table_6_impacts <- data.frame(
    Variable = var_names,
    Direct_Impact = round(as.numeric(sdm_impacts$res$direct), 4),
    Indirect_Impact = round(as.numeric(sdm_impacts$res$indirect), 4),
    Total_Impact = round(as.numeric(sdm_impacts$res$total), 4)
  )
} else {
  coefs <- coef(sp_fit)[names(coef(sp_fit)) != "(Intercept)"]
  table_6_impacts <- data.frame(
    Variable = names(coefs),
    Direct_Impact = round(as.numeric(coefs), 4),
    Indirect_Impact = round(as.numeric(coefs) * rho_val, 4),
    Total_Impact = round(as.numeric(coefs) * (1 + rho_val), 4)
  )
}
print(gt(table_6_impacts) %>%
        tab_header(title = "Table 6 (Impacts): Spatial Model Direct, Indirect & Total Effects",
                   subtitle = sprintf("rho = %.4f (SE = %.4f, p = %.5f)", rho_val, rho_se, rho_p)))

p3 <- ggplot(df_latest, aes(x = scale_y, y = scale_wy, color = quadrant)) +
  geom_point(size = 3.5, alpha = 0.85) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  scale_color_manual(values = c(
    "High-High (Hotspot)" = "#E74C3C", "Low-Low (Coldspot)" = "#3498DB",
    "Low-High Outlier" = "#F1C40F", "High-Low Outlier" = "#9B59B6", "Not Significant" = "#BDC3C7"
  )) +
  labs(
    title = "Local Indicators of Spatial Association (LISA) Diagnostic Plot",
    subtitle = sprintf("Spatial Autocorrelation Patterns for MHSCI (%s, N = %d)", latest_fy, nrow(df_latest)),
    x = "Standardized MHSCI Score (z-score)", y = "Spatially Lagged Score (W * z-score)"
  ) +
  theme_q1()

ggsave("Figure3_LISA_Spatial_Clustering.png", plot = p3, width = 8, height = 6, dpi = 300)

coords_sf <- st_as_sf(coords, coords = c("x", "y"), crs = 4326)
coords_proj <- st_transform(coords_sf, 3857)
bbox_wgs84 <- st_as_sfc(st_bbox(c(xmin = 68, ymin = 6, xmax = 98, ymax = 38), crs = st_crs(4326)))
bbox_proj <- st_transform(bbox_wgs84, 3857)
voronoi_proj <- st_cast(st_voronoi(st_union(coords_proj), envelope = bbox_proj))

voronoi_sf <- st_sf(geometry = voronoi_proj) %>%
  st_intersection(bbox_proj) %>%
  st_join(coords_proj, join = st_intersects) %>%
  filter(!is.na(state)) %>%
  distinct(state, .keep_all = TRUE) %>%
  left_join(df_latest, by = "state")

p6 <- ggplot(voronoi_sf) +
  geom_sf(aes(fill = quadrant), color = "white", linewidth = 0.4) +
  geom_sf_text(aes(label = state), size = 2.2, color = "#1A252C", fontface = "bold", check_overlap = TRUE) +
  coord_sf(crs = st_crs(3857), datum = st_crs(4326)) +
  scale_fill_manual(
    values = c(
      "High-High (Hotspot)" = "#E74C3C", "Low-Low (Coldspot)" = "#3498DB",
      "Low-High Outlier" = "#F1C40F", "High-Low Outlier" = "#9B59B6", "Not Significant" = "#ECF0F1"
    ),
    name = "LISA Spatial Cluster"
  ) +
  labs(
    title = "Spatial Choropleth & LISA Hotspot Map of Sub-National MHSCI",
    subtitle = sprintf("Geographic Distribution and Spatial Dependency Clusters (%s, N = %d)", latest_fy, nrow(voronoi_sf)),
    caption = "Voronoi polygons and label positions computed in EPSG:3857 with WGS 84 graticule datum."
  ) +
  theme_q1() +
  theme(axis.text = element_blank(), axis.ticks = element_blank(), panel.grid.major = element_blank())

ggsave("Figure6_GIS_LISA_Choropleth.png", plot = p6, width = 10, height = 8, dpi = 300)

# ------------------------------------------------------------------------------
# 5. STAGE 3: THEIL DECOMPOSITION & SHORT-PANEL CONVERGENCE (N = 34)
# ------------------------------------------------------------------------------
cat("\n=== [5] Stage 3: Theil Decomposition & Beta-Convergence Analysis ===\n")

calc_theil <- function(df) {
  years <- sort(unique(df$fy[!is.na(df$fy)]))
  res <- list()
  for (y in years) {
    sub_df <- df %>% filter(fy == y, !is.na(MHSCI), !is.na(zone))
    Y_bar <- mean(sub_df$MHSCI, na.rm = TRUE)
    N_y <- nrow(sub_df)
    if (N_y == 0 || is.na(Y_bar) || Y_bar <= 0) next
    ratio <- pmax(eps, sub_df$MHSCI / Y_bar)
    T_tot <- (1 / N_y) * sum(ratio * log(ratio), na.rm = TRUE)
    
    zonal <- sub_df %>%
      group_by(zone) %>%
      summarise(
        N_g = n(),
        Y_g = mean(MHSCI, na.rm = TRUE),
        T_g = {
          mean_g <- mean(MHSCI, na.rm = TRUE)
          r_g <- pmax(eps, MHSCI / mean_g)
          (1 / n()) * sum(r_g * log(r_g), na.rm = TRUE)
        },
        .groups = "drop"
      ) %>%
      mutate(
        r_bet = pmax(eps, Y_g / Y_bar),
        T_bet = (N_g / N_y) * r_bet * log(r_bet),
        T_wit = (N_g / N_y) * r_bet * T_g
      )
    
    T_between <- sum(zonal$T_bet, na.rm = TRUE)
    T_within <- sum(zonal$T_wit, na.rm = TRUE)
    
    res[[y]] <- data.frame(
      fy = y,
      T_Total = T_tot,
      T_Between = T_between,
      T_Within = T_within,
      Between_Share = (T_between / T_tot) * 100,
      Within_Share = (T_within / T_tot) * 100
    )
  }
  bind_rows(res)
}

theil_results <- calc_theil(transformed_df)
print(gt(theil_results) %>%
        tab_header(title = "Table 3: Longitudinal Zonal Theil Inequality Decomposition") %>%
        fmt_number(columns = 2:4, decimals = 5) %>%
        fmt_number(columns = 5:6, decimals = 2))

years_sorted <- sort(unique(transformed_df$fy[!is.na(transformed_df$fy)]))
T_span <- max(length(years_sorted) - 1, 1L)
first_fy <- years_sorted[1]
last_fy <- years_sorted[length(years_sorted)]

conv_span_df <- transformed_df %>%
  filter(fy %in% c(first_fy, last_fy), !is.na(state), !is.na(MHSCI), MHSCI > 0) %>%
  select(state, zone, fy, MHSCI) %>%
  pivot_wider(names_from = fy, values_from = MHSCI) %>%
  filter(!is.na(.data[[first_fy]]), !is.na(.data[[last_fy]])) %>%
  mutate(
    log_y0 = log(.data[[first_fy]]),
    ann_growth = (log(.data[[last_fy]]) - log(.data[[first_fy]])) / T_span
  )

beta_lm_uncond <- lm(ann_growth ~ log_y0, data = conv_span_df)
beta_lm_zone <- lm(ann_growth ~ log_y0 + factor(zone), data = conv_span_df)

b_uncond <- as.numeric(coef(beta_lm_uncond)["log_y0"])
se_uncond <- as.numeric(summary(beta_lm_uncond)$coefficients["log_y0", "Std. Error"])
p_uncond <- as.numeric(summary(beta_lm_uncond)$coefficients["log_y0", "Pr(>|t|)"])
r2_uncond <- as.numeric(summary(beta_lm_uncond)$r.squared)

b_zone <- as.numeric(coef(beta_lm_zone)["log_y0"])
se_zone <- as.numeric(summary(beta_lm_zone)$coefficients["log_y0", "Std. Error"])
p_zone <- as.numeric(summary(beta_lm_zone)$coefficients["log_y0", "Pr(>|t|)"])
r2_zone <- as.numeric(summary(beta_lm_zone)$r.squared)

implied_half_life <- ifelse(b_uncond < 0 && (1 + b_uncond * T_span) > 0,
                            log(2) / (-log(1 + b_uncond * T_span) / T_span),
                            NA_real_)

table_7_df <- data.frame(
  Metric = c(
    "Panel Span & Sample",
    "Unconditional Beta Slope (ann. growth ~ log y_0)",
    "Unconditional Beta p-value & R-squared",
    "Zone-Controlled Beta Slope (+ Zone FE)",
    "Zone-Controlled Beta p-value & R-squared",
    "Implied Half-Life (t_1/2, descriptive)",
    "Dynamic GMM Status (AR(1)/AR(2)/Sargan/Instruments)"
  ),
  Value = c(
    sprintf("N = %d states/UTs; %s to %s (span = %d yrs)", nrow(conv_span_df), first_fy, last_fy, T_span),
    sprintf("%.4f (SE: %.4f)", b_uncond, se_uncond),
    sprintf("p = %.4f | R2 = %.4f", p_uncond, r2_uncond),
    sprintf("%.4f (SE: %.4f)", b_zone, se_zone),
    sprintf("p = %.4f | R2 = %.4f", p_zone, r2_zone),
    ifelse(is.na(implied_half_life), "Not applicable (non-convergent / span bound)", sprintf("%.2f Years", implied_half_life)),
    "Omitted as primary: short T=3 limits dynamic GMM moment/AR(2) diagnostics"
  ),
  stringsAsFactors = FALSE
)

print(gt(table_7_df) %>%
        tab_header(
          title = "Table 7: Short-Panel Beta-Convergence Estimates (Growth-on-Initial-Level)",
          subtitle = "Descriptive / exploratory over short panel window; avoids T=3 GMM fallback artifacts"
        ))

pdata_clean <- transformed_df %>%
  filter(!is.na(state), !is.na(fy), !is.na(MHSCI)) %>%
  arrange(state, year_id) %>%
  pdata.frame(index = c("state", "fy"))

fe_lag_fit <- tryCatch(
  plm(log(MHSCI) ~ lag(log(MHSCI), 1), data = pdata_clean, model = "within"),
  error = function(e) NULL
)
if (!is.null(fe_lag_fit)) {
  cat(sprintf("-> Exploratory Within-FE lag slope (subject to Nickell bias for T=%d): %.4f\n",
              length(years_sorted), as.numeric(coef(fe_lag_fit)[1])))
}

p4 <- transformed_df %>%
  filter(!is.na(fy), !is.na(MHSCI), !is.na(zone)) %>%
  ggplot(aes(x = fy, y = MHSCI, group = state, color = zone)) +
  geom_line(alpha = 0.55, linewidth = 0.7) +
  geom_point(size = 2) +
  stat_summary(aes(group = 1), fun = mean, geom = "line", color = "black", linewidth = 1.4) +
  scale_color_brewer(palette = "Set1", name = "Zone") +
  labs(
    title = "Sub-National Coverage Disparity and Catching-Up Dynamics",
    subtitle = sprintf("MHSCI Trajectories (%s to %s; N = %d; Uncond. beta = %.4f, p = %.3f)",
                       first_fy, last_fy, cfg$target_n_units, b_uncond, p_uncond),
    x = "Financial Year", y = "MHSCI Coverage Index Score"
  ) +
  theme_q1()

ggsave("Figure4_Convergence_Dynamics.png", plot = p4, width = 9, height = 6, dpi = 300)

# ------------------------------------------------------------------------------
# 6. STAGE 4: DTW VS EUCLIDEAN CLUSTERING, K-DIAGNOSTICS & BOOTSTRAP (N = 34)
# ------------------------------------------------------------------------------
cat("\n=== [6] Stage 4: DTW vs Euclidean Clustering, K Selection & Bootstrap Stability ===\n")

traj_cleaned <- transformed_df %>%
  filter(!is.na(state), !is.na(fy)) %>%
  select(state, fy, DI_ANC, DI_INC, DI_PNC) %>%
  mutate(across(c(DI_ANC, DI_INC, DI_PNC), ~ ifelse(is.na(.), median(., na.rm = TRUE), .))) %>%
  mutate(state = factor(state, levels = states_34)) %>%
  arrange(state, fy) %>%
  mutate(state = as.character(state)) %>%
  nest(data = c(fy, DI_ANC, DI_INC, DI_PNC))

unique_states <- traj_cleaned$state
n_st <- length(unique_states)
stopifnot(n_st == cfg$target_n_units)

dtw_mat <- matrix(0, nrow = n_st, ncol = n_st, dimnames = list(unique_states, unique_states))
euc_mat <- matrix(0, nrow = n_st, ncol = n_st, dimnames = list(unique_states, unique_states))

for (i in seq_len(n_st)) {
  for (j in seq_len(n_st)) {
    if (i < j) {
      m_i <- as.matrix(traj_cleaned$data[[i]][, 2:4])
      m_j <- as.matrix(traj_cleaned$data[[j]][, 2:4])
      d_dtw <- dtw(m_i, m_j, distance.only = TRUE)$distance
      d_euc <- sqrt(sum((m_i - m_j)^2))
      dtw_mat[i, j] <- d_dtw; dtw_mat[j, i] <- d_dtw
      euc_mat[i, j] <- d_euc; euc_mat[j, i] <- d_euc
    }
  }
}

calc_ari <- function(cl1, cl2) {
  tab <- table(cl1, cl2)
  comb2 <- function(x) ifelse(x < 2, 0, x * (x - 1) / 2)
  sum_comb_ij <- sum(comb2(tab))
  sum_comb_i <- sum(comb2(rowSums(tab)))
  sum_comb_j <- sum(comb2(colSums(tab)))
  total_comb <- comb2(length(cl1))
  expected_idx <- (sum_comb_i * sum_comb_j) / max(total_comb, 1)
  max_idx <- 0.5 * (sum_comb_i + sum_comb_j)
  denom <- max_idx - expected_idx
  if (abs(denom) < .Machine$double.eps) return(1.0)
  (sum_comb_ij - expected_idx) / denom
}

k_diag_tbl <- map_dfr(cfg$k_candidates, function(k_val) {
  pam_dtw_k <- pam(as.dist(dtw_mat), k = k_val, diss = TRUE)
  pam_euc_k <- pam(as.dist(euc_mat), k = k_val, diss = TRUE)
  sil_dtw_k <- mean(silhouette(pam_dtw_k$clustering, as.dist(dtw_mat))[, "sil_width"])
  sil_euc_k <- mean(silhouette(pam_euc_k$clustering, as.dist(euc_mat))[, "sil_width"])
  ari_k <- calc_ari(pam_dtw_k$clustering, pam_euc_k$clustering)
  data.frame(
    K = k_val,
    DTW_Mean_Silhouette = sil_dtw_k,
    Euclidean_Mean_Silhouette = sil_euc_k,
    ARI_DTW_vs_Euclidean = ari_k
  )
})

print(gt(k_diag_tbl) %>%
        tab_header(title = "Table 4: Cluster Selection Diagnostics (K = 2 to 6) & DTW vs Euclidean") %>%
        fmt_number(columns = c(DTW_Mean_Silhouette, Euclidean_Mean_Silhouette, ARI_DTW_vs_Euclidean), decimals = 4))

pam_base <- pam(as.dist(dtw_mat), k = cfg$k_star, diss = TRUE)
base_cl <- pam_base$clustering

boot_aris <- replicate(cfg$n_boot, {
  idx_boot <- sample(seq_len(n_st), size = n_st, replace = TRUE)
  d_sub <- dtw_mat[idx_boot, idx_boot]
  pam_sub <- pam(as.dist(d_sub), k = cfg$k_star, diss = TRUE)
  uniq_idx <- which(!duplicated(idx_boot))
  calc_ari(base_cl[idx_boot[uniq_idx]], pam_sub$clustering[uniq_idx])
})

cat(sprintf("-> DTW Bootstrap Stability (B = %d resamples, K* = %d, N = %d): Mean ARI = %.4f (SD = %.4f).\n",
            cfg$n_boot, cfg$k_star, n_st, mean(boot_aris, na.rm = TRUE), sd(boot_aris, na.rm = TRUE)))

pam_euc_star <- pam(as.dist(euc_mat), k = cfg$k_star, diss = TRUE)

raw_cluster_map <- data.frame(
  state = unique_states,
  raw_cl = as.integer(pam_base$clustering),
  euclidean_cluster = paste0("Euc_C", as.integer(pam_euc_star$clustering)),
  stringsAsFactors = FALSE
) %>%
  distinct(state, .keep_all = TRUE)

mhsci_for_order <- transformed_df %>%
  filter(!is.na(state), !is.na(MHSCI))

if (nrow(mhsci_for_order) == 0L) {
  stop("No non-missing MHSCI values available to order clusters.")
}

cluster_order <- mhsci_for_order %>%
  inner_join(raw_cluster_map %>% select(state, raw_cl), by = "state") %>%
  filter(!is.na(raw_cl)) %>%
  group_by(raw_cl) %>%
  summarise(mean_mhsci = mean(MHSCI, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(mean_mhsci), raw_cl) %>%
  mutate(rank_id = row_number())

archetype_labels_ordered <- c(
  "Archetype 1: Resilient High-Performers",
  "Archetype 2: Dynamic Catching-Up Systems",
  "Archetype 3: Uneven Continuum / Reporting-Bottlenecked",
  "Archetype 4: Stagnating / High-Vulnerability Systems"
)

n_clusters_found <- nrow(cluster_order)
if (n_clusters_found <= length(archetype_labels_ordered)) {
  cluster_order$archetype <- archetype_labels_ordered[seq_len(n_clusters_found)]
} else {
  cluster_order$archetype <- paste0("Archetype ", cluster_order$rank_id)
}

cluster_df <- raw_cluster_map %>%
  left_join(cluster_order %>% select(raw_cl, archetype, mean_mhsci), by = "raw_cl") %>%
  mutate(archetype = ifelse(is.na(archetype), "Unassigned", archetype)) %>%
  select(state, archetype, euclidean_cluster)

transformed_df <- transformed_df %>%
  select(-any_of(c("archetype", "euclidean_cluster"))) %>%
  left_join(cluster_df, by = "state")

table_5_df <- transformed_df %>%
  filter(fy == latest_fy) %>%
  distinct(state, .keep_all = TRUE) %>%
  mutate(
    state_display = ifelse(state %in% cfg$private_dominant_states, paste0(state, "*"), state)
  ) %>%
  select(state = state_display, zone, MHSCI, archetype, euclidean_cluster) %>%
  arrange(archetype, desc(MHSCI), state)

cat(sprintf("-> Table 5 rows in %s: %d units (target N = %d).\n",
            latest_fy, nrow(table_5_df), cfg$target_n_units))

print(gt(table_5_df) %>%
        tab_header(
          title = "Table 5: HMIS-Derived Public Health Policy Archetype Assignments (Latest Period)",
          subtitle = sprintf("N = %d States/UTs | Financial Year: %s | *High private-sector obstetric utilization",
                             nrow(table_5_df), latest_fy)
        ) %>%
        fmt_number(columns = MHSCI, decimals = 4))

p5 <- transformed_df %>%
  filter(!is.na(fy), !is.na(MHSCI), !is.na(archetype)) %>%
  ggplot(aes(x = fy, y = MHSCI, group = state, color = archetype)) +
  geom_line(linewidth = 0.8, alpha = 0.75) +
  geom_point(size = 2) +
  facet_wrap(~archetype, ncol = 2) +
  scale_color_manual(values = c("#27AE60", "#2980B9", "#E67E22", "#C0392B")) +
  labs(
    title = "Dynamic Trajectory Profiling and Policy Archetypes",
    subtitle = sprintf("Time-Series K-Medoids Clustering (K* = %d, N = %d) via Pairwise DTW Alignment (Boot ARI = %.3f)",
                       cfg$k_star, cfg$target_n_units, mean(boot_aris, na.rm = TRUE)),
    x = "Financial Year", y = "MHSCI Index Trajectory"
  ) +
  theme_q1() +
  theme(legend.position = "none")

ggsave("Figure5_Policy_Archetypes.png", plot = p5, width = 10, height = 7, dpi = 300)

# ------------------------------------------------------------------------------
# 7. STAGE 5: RMNCH+A CONTINUUM RADAR & VELOCITY-LEVEL TRAJECTORY PLOT
# ------------------------------------------------------------------------------
cat("\n=== [7] Stage 5: Continuum Radar Profiles & Level-Velocity Trajectories ===\n")

radar_df <- transformed_df %>%
  filter(!is.na(archetype)) %>%
  group_by(archetype) %>%
  summarise(
    Antenatal = mean(DI_ANC, na.rm = TRUE),
    Intranatal = mean(DI_INC, na.rm = TRUE),
    Postnatal = mean(DI_PNC, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = -archetype, names_to = "Domain", values_to = "Score")

p7 <- ggplot(radar_df, aes(x = Domain, y = Score, group = archetype, color = archetype, fill = archetype)) +
  geom_polygon(alpha = 0.25, linewidth = 1) +
  geom_point(size = 3) +
  coord_polar(clip = "off") +
  facet_wrap(~archetype, ncol = 2) +
  scale_color_manual(values = c("#27AE60", "#2980B9", "#E67E22", "#C0392B")) +
  scale_fill_manual(values = c("#27AE60", "#2980B9", "#E67E22", "#C0392B")) +
  labs(
    title = "Care Continuum Radar Profiles by Policy Archetype",
    subtitle = "Domain Performance Across Antenatal, Intranatal, and Postnatal Care Continuum",
    y = "Domain Coverage Score (%)"
  ) +
  theme_q1() +
  theme(legend.position = "none", axis.title.x = element_blank(), plot.margin = margin(14, 24, 14, 24))

ggsave("Figure7_Radar_Profiles.png", plot = p7, width = 9.5, height = 8, dpi = 300)

phase_df <- transformed_df %>%
  filter(!is.na(MHSCI), !is.na(archetype)) %>%
  group_by(state) %>%
  arrange(year_id) %>%
  mutate(
    velocity = MHSCI - dplyr::lag(MHSCI),
    acceleration = velocity - dplyr::lag(velocity)
  ) %>%
  filter(!is.na(velocity)) %>%
  ungroup()

p8 <- ggplot(phase_df, aes(x = MHSCI, y = velocity, color = archetype)) +
  geom_path(aes(group = state), alpha = 0.45, linewidth = 0.65,
            arrow = arrow(length = unit(0.15, "cm"), type = "closed")) +
  geom_point(aes(size = year_id), alpha = 0.85) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  scale_color_manual(values = c("#27AE60", "#2980B9", "#E67E22", "#C0392B"), name = "Policy Archetype") +
  labs(
    title = "Level-Versus-Change Velocity Trajectories of Health System Coverage",
    subtitle = "Mapping Annual Coverage Change (Delta MHSCI) Against Score Level by Archetype",
    x = "Absolute MHSCI Coverage Score Level",
    y = "Annual Progress Change (Delta MHSCI / Delta t)"
  ) +
  theme_q1()

ggsave("Figure8_Level_Velocity_Trajectories.png", plot = p8, width = 10, height = 7, dpi = 300)
cat("\n==============================================================================\n")
cat("Revised Clinically Anchored Pipeline (N = 34) Completed Successfully.\n")
cat("==============================================================================\n")
