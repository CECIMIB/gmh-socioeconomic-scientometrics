# Script: 02_statistical_analysis.R
# Study: Socioeconomic development and knowledge generation in global mental health
# Purpose: Estimate stratified OLS regressions (Stage 1), REML meta-analyses (Stage 2),
#          exploratory REML meta-regressions (Stage 3), temporal trend sensitivity
#          models, and population-adjusted rate models.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(jsonlite)
  library(metafor)
  library(sandwich)
  library(lmtest)
  library(openxlsx)
})

options("openxlsx.creator" = "")
OUT_DIR <- "output"

df_income_year    <- readRDS(file.path(OUT_DIR, "df_income_year.rds"))
moderators_income <- readRDS(file.path(OUT_DIR, "moderators_income.rds"))

income_order <- c("High income", "Upper middle income", "Lower middle income", "Low income")


# --- 1. Domain indicator definitions ---

dom_ede <- data.frame(
  ID = c("A", "B", "C", "D", "E", "G", "H", "I", "J"),
  Indicator = c(
    "Current health expenditure (% of GDP)",
    "GDP per capita (current US$)",
    "Human Development Index",
    "Out-of-pocket expenditure (% of current health expenditure)",
    "Research and development expenditure (% of GDP)",
    "Average years of schooling",
    "Literacy rate, adult total (% of people ages 15 and above)",
    "Literacy rate, youth total (% of people ages 15-24)",
    "Share of population with no formal education"
  ),
  Role = rep("i", 9),
  stringsAsFactors = FALSE
)

dom_gh <- data.frame(
  ID = LETTERS[1:11],
  Indicator = c(
    "Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes",
    "Homicide rate", "Life expectancy at birth, total (years)",
    "Life expectancy both sexes", "Life expectancy of men", "Life expectancy of women",
    "Nurses and midwives (per 1,000 people)", "Physicians (per 1,000 people)",
    "The Universal Health Coverage (UHC) Service Coverage Index",
    "Child mortality rate", "Deaths"
  ),
  Role = c("d", "d", "d", "d", "d", "d", "i", "i", "d", "d", "d"),
  stringsAsFactors = FALSE
)

dom_mh <- data.frame(
  ID = LETTERS[1:24],
  Indicator = c(
    "Anxiety disorders (DALYs)", "Anxiety disorders (Prevalence)",
    "Beds for mental health in general hospitals (per 100,000)",
    "Beds in community residential facilities (per 100,000)",
    "Beds in mental hospitals (per 100,000)",
    "Bipolar disorder (DALYs)", "Bipolar disorder (Prevalence)",
    "Eating disorders (DALYs)", "Eating disorders (Prevalence)",
    "Government expenditures on mental health as a percentage of total government expenditures on health (%)",
    "Mental health day treatment facilities (per 100,000)",
    "Mental health outpatient facilities (per 100,000)",
    "Mental health units in general hospitals (per 100,000)",
    "Mental health units in general hospitals admissions (per 100,000)",
    "Mental hospital admissions (per 100,000)",
    "Nurses working in mental health sector (per 100,000)",
    "Outpatient visits (per 100,000)",
    "Psychiatrists working in mental health sector (per 100,000)",
    "Psychologists working in mental health sector (per 100,000)",
    "Schizophrenia (DALYs)", "Schizophrenia (Prevalence)",
    "Social workers working in mental health sector (per 100,000)",
    "Self-reported life satisfaction", "Share of people who say they are happy"
  ),
  Role = c("d", "d", "d", "d", "d", "d", "d", "d", "d", "i", "d", "d",
           "d", "d", "d", "i", "d", "i", "i", "d", "d", "d", "d", "d"),
  stringsAsFactors = FALSE
)

dom_ip <- data.frame(
  ID = LETTERS[1:6],
  Indicator = c(
    "Share of population living in extreme poverty", "Gini index",
    "Income inequality: Atkinson index",
    "Lifespan inequality: Gini coefficient in men",
    "Lifespan inequality: Gini coefficient in women",
    "Multidimensional Poverty Index (MPI)"
  ),
  Role = rep("i", 6),
  stringsAsFactors = FALSE
)

dom_gov <- data.frame(
  ID = LETTERS[1:9],
  Indicator = c(
    "Functioning government index", "Human rights index",
    "LGBT+ legal equality index", "Political corruption index",
    "Private civil liberties index", "Rigorous and impartial public administration index",
    "State capacity index", "Corruption Perception Index",
    "Percentage of territory effectively controlled by government"
  ),
  Role = rep("i", 9),
  stringsAsFactors = FALSE
)

domains_list <- list(
  "Economy Development Education" = dom_ede,
  "Global Health"                 = dom_gh,
  "Mental Health Well-being"      = dom_mh,
  "Inequality Poverty"            = dom_ip,
  "Governance"                    = dom_gov
)


# --- 2. Stage 1 (stratified regressions), Stage 2 (REML pooling), Stage 3 (meta-regression) ---

fit_stage1 <- function(ind_df) {
  out <- vector("list", nrow(ind_df) * length(income_order))
  k <- 0L
  for (lvl in income_order) {
    sub <- df_income_year %>% filter(income_level == lvl)
    for (i in seq_len(nrow(ind_df))) {
      nm   <- ind_df$Indicator[i]
      role <- ind_df$Role[i]
      id   <- ind_df$ID[i]
      if (!(nm %in% names(sub))) next
      k <- k + 1L
      s <- sub %>%
        select(date, publications, val = all_of(nm)) %>%
        filter(!is.na(val), !is.na(publications))
      
      if (nrow(s) >= 3L && !is.na(sd(s$val)) && sd(s$val) > 0 && sd(s$publications) > 0) {
        mod <- if (role == "d") lm(val ~ publications, data = s) else lm(publications ~ val, data = s)
        sm  <- summary(mod)
        cf  <- sm$coefficients
        ci  <- confint(mod)[2, ]
        f   <- sm$fstatistic
        pF  <- pf(f[1], f[2], f[3], lower.tail = FALSE)
        out[[k]] <- tibble(
          income_level = lvl, ID = id, indicator = nm, indicator_role = role,
          n_years = nrow(s), year_min = min(s$date), year_max = max(s$date),
          beta_1 = cf[2, 1], ci_lower = ci[1], ci_upper = ci[2],
          beta_1_standardized = cor(s$val, s$publications),
          intercept = cf[1, 1], p_value = cf[2, 4],
          std_error_beta1 = cf[2, 2], residual_std_error = sm$sigma,
          t_value = cf[2, 3], r_squared = sm$r.squared,
          adjusted_r_squared = sm$adj.r.squared, f_statistic = f[1],
          p_value_f = pF, DF_residual = sm$df[2]
        )
      } else {
        out[[k]] <- tibble(
          income_level = lvl, ID = id, indicator = nm, indicator_role = role,
          n_years = nrow(s),
          year_min = ifelse(nrow(s) > 0L, min(s$date), NA_real_),
          year_max = ifelse(nrow(s) > 0L, max(s$date), NA_real_),
          beta_1 = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_,
          beta_1_standardized = NA_real_, intercept = NA_real_, p_value = NA_real_,
          std_error_beta1 = NA_real_, residual_std_error = NA_real_,
          t_value = NA_real_, r_squared = NA_real_, adjusted_r_squared = NA_real_,
          f_statistic = NA_real_, p_value_f = NA_real_, DF_residual = NA_real_
        )
      }
    }
  }
  res <- bind_rows(out)
  res$p_fdr   <- p.adjust(res$p_value, method = "BH")
  res$p_stars <- cut(res$p_value, c(-Inf, 0.001, 0.01, 0.05, Inf),
                     labels = c("***", "**", "*", ""))
  res
}

fit_stage2 <- function(s1_df) {
  inds <- unique(s1_df$indicator)
  res <- bind_rows(lapply(inds, function(ind) {
    sub <- s1_df %>% filter(indicator == ind, !is.na(beta_1), !is.na(std_error_beta1))
    empty <- tibble(indicator = ind, k = nrow(sub), beta_1_meta = NA_real_,
                    ci_lower = NA_real_, ci_upper = NA_real_, p_value = NA_real_,
                    tau2 = NA_real_, I2 = NA_real_, Q = NA_real_, Q_p_value = NA_real_)
    if (nrow(sub) < 2L) return(empty)
    tryCatch({
      m <- rma(yi = beta_1, sei = std_error_beta1, data = sub, method = "REML",
               control = list(stepadj = 0.5, maxiter = 1000))
      tibble(indicator = ind, k = m$k, beta_1_meta = as.numeric(m$b[1]),
             ci_lower = m$ci.lb, ci_upper = m$ci.ub, p_value = m$pval,
             tau2 = m$tau2, I2 = m$I2, Q = m$QE, Q_p_value = m$QEp)
    }, error = function(e) empty)
  }))
  res$p_fdr   <- p.adjust(res$p_value, method = "BH")
  res$Q_p_fdr <- p.adjust(res$Q_p_value, method = "BH")
  res$p_stars <- cut(res$p_value, c(-Inf, 0.001, 0.01, 0.05, Inf),
                     labels = c("***", "**", "*", ""))
  res
}

moderator_vars <- setdiff(names(moderators_income), "income_level")

fit_stage3 <- function(s1_df, s2_df) {
  df_mod  <- left_join(s1_df, moderators_income, by = "income_level")
  init_i2 <- select(s2_df, indicator, I2_initial = I2)
  empty_row <- function(ind, mod, k_val) {
    tibble(indicator = ind, moderator = mod, k = k_val,
           beta_meta = NA_real_, se = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_,
           p_value = NA_real_, residual_I2 = NA_real_, beta_mod = NA_real_, p_mod = NA_real_)
  }
  
  res <- bind_rows(lapply(unique(df_mod$indicator), function(ind) {
    ind_df <- df_mod %>% filter(indicator == ind, !is.na(beta_1), !is.na(std_error_beta1))
    if (nrow(ind_df) < 3L) return(empty_row(ind, NA_character_, nrow(ind_df)))
    bind_rows(lapply(moderator_vars, function(mod) {
      d_m <- ind_df %>% filter(!is.na(.data[[mod]]))
      if (nrow(d_m) < 3L || is.na(sd(d_m[[mod]])) || sd(d_m[[mod]]) == 0) {
        return(empty_row(ind, mod, nrow(d_m)))
      }
      d_m$yi <- d_m$beta_1
      fmla   <- as.formula(paste0("yi ~ `", mod, "`"))
      m <- tryCatch(
        rma(fmla, sei = std_error_beta1, data = d_m, method = "REML",
            control = list(stepadj = 0.5, maxiter = 1000)),
        error = function(e) NULL
      )
      if (is.null(m)) return(empty_row(ind, mod, nrow(d_m)))
      tibble(
        indicator = ind, moderator = mod, k = m$k,
        beta_meta = as.numeric(m$b[1, 1]), se = m$se[1],
        ci_lower = m$ci.lb[1], ci_upper = m$ci.ub[1], p_value = m$pval[1],
        residual_I2 = m$I2, beta_mod = as.numeric(m$b[2, 1]), p_mod = m$pval[2]
      )
    }))
  })) %>%
    left_join(init_i2, by = "indicator") %>%
    relocate(I2_initial, .before = residual_I2)
  
  res$p_mod_fdr <- p.adjust(res$p_mod, method = "BH")
  res
}

s1_all <- lapply(domains_list, fit_stage1)
s2_all <- lapply(s1_all, fit_stage2)
s3_all <- Map(fit_stage3, s1_all, s2_all)

write.xlsx(s1_all, file.path(OUT_DIR, "Supplementary_Material_3_Regressions.xlsx"))
write.xlsx(s2_all, file.path(OUT_DIR, "Supplementary_Material_4_MetaAnalysis.xlsx"))
write.xlsx(s3_all, file.path(OUT_DIR, "Supplementary_Material_5_MetaRegression.xlsx"))


# --- 3. Temporal trend and population-adjusted sensitivity analyses ---

# Query official World Bank income-group population totals (1960-2023)
wb_pop_url <- paste0(
  "https://api.worldbank.org/v2/country/HIC;UMC;LMC;LIC/indicator/",
  "SP.POP.TOTL?date=1960:2023&format=json&per_page=1000"
)
wb_raw <- fromJSON(wb_pop_url)[[2]]
wb_pop <- tibble(
  income_level = str_trim(wb_raw$country$value),
  date         = as.numeric(wb_raw$date),
  pop_wb       = as.numeric(wb_raw$value)
) %>%
  filter(income_level %in% income_order)

ede_indicators <- dom_ede$Indicator

df_ede_panel <- df_income_year %>%
  select(income_level, date, publications, all_of(ede_indicators)) %>%
  left_join(wb_pop, by = c("income_level", "date")) %>%
  mutate(rate_per_million = publications / (pop_wb / 1e6))

# Newey-West HAC estimator requires at least 6 annual observations
newey_west_test <- function(mod, n_obs) {
  if (n_obs < 6L) return(c(se = NA_real_, p = NA_real_))
  tryCatch({
    vc <- sandwich::NeweyWest(mod, prewhite = FALSE, adjust = TRUE)
    ct <- lmtest::coeftest(mod, vcov. = vc)
    c(se = as.numeric(ct[2, 2]), p = as.numeric(ct[2, 4]))
  }, error = function(e) c(se = NA_real_, p = NA_real_))
}

ar1_resid <- function(e) {
  if (length(e) >= 4L && sd(e) > 0) cor(e[-1], e[-length(e)]) else NA_real_
}

run_sensitivity_models <- function(panel_df, outcome_col) {
  rows <- list()
  for (lvl in income_order) {
    sub <- panel_df %>% filter(income_level == lvl) %>% arrange(date)
    for (ind in ede_indicators) {
      s <- sub %>%
        select(year = date, y = all_of(outcome_col), x = all_of(ind)) %>%
        filter(!is.na(y), !is.na(x)) %>%
        arrange(year)
      n <- nrow(s)
      if (n < 3L) next
      
      cor_xy <- cor(s$x, s$year)
      vif_y  <- ifelse(abs(cor_xy) < 1, 1 / (1 - cor_xy^2), NA_real_)
      
      # Unadjusted bivariate OLS
      m0   <- lm(y ~ x, data = s)
      c0   <- summary(m0)$coefficients
      nw0  <- newey_west_test(m0, n)
      bs0  <- c0[2, 1] * sd(s$x) / sd(s$y)
      
      # Linear calendar-year adjustment
      m1   <- lm(y ~ x + year, data = s)
      c1   <- summary(m1)$coefficients
      nw1  <- newey_west_test(m1, n)
      bs1  <- c1[2, 1] * sd(s$x) / sd(s$y)
      
      # Quadratic calendar-year adjustment (fitted when n >= 6)
      if (n >= 6L) {
        m2    <- lm(y ~ x + year + I(year^2), data = s)
        c2    <- summary(m2)$coefficients
        nw2   <- newey_west_test(m2, n)
        b_q   <- c2[2, 1]; se_q <- c2[2, 2]; p_q <- c2[2, 4]
        se_qh <- unname(nw2["se"]); p_qh <- unname(nw2["p"])
      } else {
        b_q <- se_q <- p_q <- se_qh <- p_qh <- NA_real_
      }
      
      # Log-transformed outcome with linear year term
      s$logy <- log(s$y)
      m3     <- lm(logy ~ x + year, data = s)
      c3     <- summary(m3)$coefficients
      nw3    <- newey_west_test(m3, n)
      bs3    <- c3[2, 1] * sd(s$x) / sd(s$logy)
      
      # Annualized first differences (handles irregular 5-year schooling intervals)
      dt   <- diff(s$year)
      s_fd <- tibble(dy = diff(s$y) / dt, dx = diff(s$x) / dt)
      n_fd <- nrow(s_fd)
      m4   <- lm(dy ~ dx, data = s_fd)
      c4   <- summary(m4)$coefficients
      nw4  <- newey_west_test(m4, n_fd)
      
      rows[[length(rows) + 1L]] <- tibble(
        income_level = lvl, indicator = ind,
        n_years = n, year_min = min(s$year), year_max = max(s$year),
        cor_x_year = cor_xy, vif_year = vif_y,
        beta_0 = c0[2, 1], beta_std_0 = bs0, se_0 = c0[2, 2], p_0 = c0[2, 4], p_0_hac = unname(nw0["p"]),
        r2_0 = summary(m0)$r.squared, rho1_0 = ar1_resid(resid(m0)),
        beta_lin = c1[2, 1], beta_std_lin = bs1, se_lin_ols = c1[2, 2], p_lin_ols = c1[2, 4],
        se_lin_hac = unname(nw1["se"]), p_lin_hac = unname(nw1["p"]),
        r2_lin = summary(m1)$r.squared, rho1_lin = ar1_resid(resid(m1)),
        beta_quad = b_q, se_quad_ols = se_q, p_quad_ols = p_q, se_quad_hac = se_qh, p_quad_hac = p_qh,
        beta_log = c3[2, 1], beta_std_log = bs3, se_log_ols = c3[2, 2], p_log_ols = c3[2, 4], p_log_hac = unname(nw3["p"]),
        n_fd = n_fd, beta_fd = c4[2, 1], se_fd_ols = c4[2, 2], p_fd_ols = c4[2, 4], p_fd_hac = unname(nw4["p"])
      )
    }
  }
  
  res <- bind_rows(rows)
  res$p_fdr_0        <- p.adjust(res$p_0, method = "BH")
  res$p_fdr_lin_ols  <- p.adjust(res$p_lin_ols, method = "BH")
  res$p_fdr_lin_hac  <- p.adjust(res$p_lin_hac, method = "BH")
  res$p_fdr_quad_ols <- p.adjust(res$p_quad_ols, method = "BH")
  res$p_fdr_quad_hac <- p.adjust(res$p_quad_hac, method = "BH")
  res$p_fdr_log_ols  <- p.adjust(res$p_log_ols, method = "BH")
  res$p_fdr_log_hac  <- p.adjust(res$p_log_hac, method = "BH")
  res$p_fdr_fd_ols   <- p.adjust(res$p_fd_ols, method = "BH")
  res$p_fdr_fd_hac   <- p.adjust(res$p_fd_hac, method = "BH")
  res
}

pool_sensitivity_models <- function(sens_df) {
  pool_one <- function(df, b_col, se_col, suffix) {
    out <- bind_rows(lapply(ede_indicators, function(ind) {
      sub <- df %>% filter(indicator == ind, !is.na(.data[[b_col]]), !is.na(.data[[se_col]]))
      empty <- tibble(indicator = ind, b = NA_real_, lo = NA_real_, hi = NA_real_, p = NA_real_, I2 = NA_real_)
      if (nrow(sub) < 2L) return(empty)
      m <- tryCatch(
        rma(yi = sub[[b_col]], sei = sub[[se_col]], method = "REML",
            control = list(stepadj = 0.5, maxiter = 1000)),
        error = function(e) NULL
      )
      if (is.null(m)) return(empty)
      tibble(indicator = ind, b = as.numeric(m$b[1]), lo = m$ci.lb, hi = m$ci.ub, p = m$pval, I2 = m$I2)
    }))
    out$p_fdr <- p.adjust(out$p, method = "BH")
    names(out)[-1] <- paste0(names(out)[-1], "_", suffix)
    out
  }
  
  pool_one(sens_df, "beta_0", "se_0", "0") %>%
    left_join(pool_one(sens_df, "beta_lin", "se_lin_ols", "lin"), by = "indicator") %>%
    left_join(pool_one(sens_df, "beta_quad", "se_quad_ols", "quad"), by = "indicator") %>%
    left_join(pool_one(sens_df, "beta_log", "se_log_ols", "log"), by = "indicator") %>%
    left_join(pool_one(sens_df, "beta_fd", "se_fd_ols", "fd"), by = "indicator")
}

summarise_persistence <- function(df_ref, df_test) {
  orig_sig <- df_ref$p_0 < 0.05
  s0       <- sign(df_ref$beta_0)
  tibble(
    Specification = c(
      "Bivariate (unadjusted)",
      "Linear year (OLS SE)", "Linear year (HAC SE)",
      "Quadratic year (OLS SE)", "Quadratic year (HAC SE)",
      "Log-linear + year (OLS SE)", "Log-linear + year (HAC SE)",
      "First differences (OLS SE)", "First differences (HAC SE)"
    ),
    Orig_Sig = sum(orig_sig, na.rm = TRUE),
    Same_Sign = c(
      sum(orig_sig & sign(df_test$beta_0) == s0, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_lin) == s0, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_lin) == s0 & !is.na(df_test$p_lin_hac), na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_quad) == s0, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_quad) == s0 & !is.na(df_test$p_quad_hac), na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_log) == s0, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_log) == s0 & !is.na(df_test$p_log_hac), na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_fd) == s0, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_fd) == s0 & !is.na(df_test$p_fd_hac), na.rm = TRUE)
    ),
    Nom_p05_Same_Sign = c(
      sum(orig_sig & sign(df_test$beta_0) == s0 & df_test$p_0 < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_lin) == s0 & df_test$p_lin_ols < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_lin) == s0 & df_test$p_lin_hac < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_quad) == s0 & df_test$p_quad_ols < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_quad) == s0 & df_test$p_quad_hac < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_log) == s0 & df_test$p_log_ols < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_log) == s0 & df_test$p_log_hac < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_fd) == s0 & df_test$p_fd_ols < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_fd) == s0 & df_test$p_fd_hac < 0.05, na.rm = TRUE)
    ),
    FDR_p05_Same_Sign = c(
      sum(orig_sig & sign(df_test$beta_0) == s0 & df_test$p_fdr_0 < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_lin) == s0 & df_test$p_fdr_lin_ols < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_lin) == s0 & df_test$p_fdr_lin_hac < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_quad) == s0 & df_test$p_fdr_quad_ols < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_quad) == s0 & df_test$p_fdr_quad_hac < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_log) == s0 & df_test$p_fdr_log_ols < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_log) == s0 & df_test$p_fdr_log_hac < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_fd) == s0 & df_test$p_fdr_fd_ols < 0.05, na.rm = TRUE),
      sum(orig_sig & sign(df_test$beta_fd) == s0 & df_test$p_fdr_fd_hac < 0.05, na.rm = TRUE)
    )
  )
}

sens_counts <- run_sensitivity_models(df_ede_panel, "publications")
meta_counts <- pool_sensitivity_models(sens_counts)
pers_counts <- summarise_persistence(sens_counts, sens_counts)

sens_rates  <- run_sensitivity_models(df_ede_panel, "rate_per_million")
meta_rates  <- pool_sensitivity_models(sens_rates)
pers_rates  <- summarise_persistence(sens_counts, sens_rates)

comp_counts_rates <- sens_counts %>%
  select(income_level, indicator, n_years, beta_0_cnt = beta_0, r_cnt = beta_std_0, p_fdr_cnt = p_fdr_0) %>%
  left_join(
    sens_rates %>% select(income_level, indicator, beta_0_rate = beta_0, r_rate = beta_std_0, p_fdr_rate = p_fdr_0),
    by = c("income_level", "indicator")
  )

write.xlsx(
  list(
    Temporal_36_Models      = sens_counts,
    Persistence_Summary     = pers_counts,
    Meta_Analysis_Temporal  = meta_counts,
    Income_Year_EDE_Dataset = df_ede_panel
  ),
  file.path(OUT_DIR, "Supplementary_Material_6_Temporal_Sensitivity.xlsx")
)

write.xlsx(
  list(
    PopRate_36_Models         = sens_rates,
    Counts_vs_Rates_Comp      = comp_counts_rates,
    Persistence_Summary_Rates = pers_rates,
    Meta_Analysis_Rates       = meta_rates
  ),
  file.path(OUT_DIR, "Supplementary_Material_7_Population_Rates.xlsx")
)


# --- 4. Export formatted main-text Tables 1 and 2 ---

fmt_p_table <- function(p) {
  ifelse(is.na(p), "NA", ifelse(p < 0.001, sprintf("%.2e", p), sprintf("%.4f", p)))
}

s1_ede <- s1_all[["Economy Development Education"]]
s2_ede <- s2_all[["Economy Development Education"]]
s3_ede <- s3_all[["Economy Development Education"]]

table1_fmt <- s2_ede %>%
  transmute(
    Indicator = indicator,
    k = k,
    `Pooled coefficient (βpooled)` = ifelse(is.na(beta_1_meta), "Not estimable", sprintf("%.3f", beta_1_meta)),
    `95% CI`  = ifelse(is.na(beta_1_meta), "Not estimable", sprintf("(%.3f to %.3f)", ci_lower, ci_upper)),
    p         = fmt_p_table(p_value),
    `p (FDR)` = fmt_p_table(p_fdr),
    `I² (%)`  = ifelse(is.na(I2), "Not estimable", sprintf("%.1f", I2)),
    Q         = ifelse(is.na(Q), "Not estimable", sprintf("%.1f*", Q))
  )

table2_pairs <- tibble(
  indicator = c(
    rep("Current health expenditure (% of GDP)", 3),
    rep("Out-of-pocket expenditure (% of current health expenditure)", 3),
    rep("Research and development expenditure (% of GDP)", 3),
    rep("Average years of schooling", 4),
    rep("Literacy rate, adult total (% of people ages 15 and above)", 3),
    rep("Literacy rate, youth total (% of people ages 15-24)", 3)
  ),
  moderator = c(
    "Literacy rate, adult total (% of people ages 15 and above)",
    "Literacy rate, youth total (% of people ages 15-24)",
    "Research and development expenditure (% of GDP)",
    "Political corruption index",
    "Human Development Index",
    "State capacity index",
    "Average years of schooling",
    "State capacity index",
    "Literacy rate, adult total (% of people ages 15 and above)",
    "GDP per capita (current US$)",
    "State capacity index",
    "avg_citations_per_paper",
    "Political corruption index",
    "State capacity index",
    "Research and development expenditure (% of GDP)",
    "Political corruption index",
    "GDP per capita (current US$)",
    "State capacity index",
    "Political corruption index"
  )
)

table2_fmt <- table2_pairs %>%
  left_join(s3_ede, by = c("indicator", "moderator")) %>%
  transmute(
    Indicator = indicator,
    Moderator = recode(moderator, "avg_citations_per_paper" = "Average citations per paper"),
    `Intercept β0 (95% CI)` = sprintf("%.2f (%.2f to %.2f)", beta_meta, ci_lower, ci_upper),
    p0                = fmt_p_table(p_value),
    `βmod`            = ifelse(abs(beta_mod) < 1, sprintf("%.4f", beta_mod), sprintf("%.2f", beta_mod)),
    pmod              = fmt_p_table(p_mod),
    `pmod (FDR)`      = fmt_p_table(p_mod_fdr),
    `Initial I² (%)`  = sprintf("%.2f", I2_initial),
    `Residual I² (%)` = sprintf("%.2f", residual_I2)
  )

write.xlsx(
  list(Table_1_MetaAnalysis = table1_fmt, Table_2_MetaRegression = table2_fmt),
  file.path(OUT_DIR, "Tables_1_and_2_Clean.xlsx")
)

saveRDS(
  list(
    df_ede_panel      = df_ede_panel,
    moderators_income = moderators_income,
    s1_ede            = s1_ede,
    s2_ede            = s2_ede,
    s3_ede            = s3_ede,
    sens_counts       = sens_counts,
    meta_counts       = meta_counts,
    pers_counts       = pers_counts,
    sens_rates        = sens_rates,
    meta_rates        = meta_rates,
    pers_rates        = pers_rates
  ),
  file.path(OUT_DIR, "analysis_results.rds")
)

message("02_statistical_analysis.R completed.")