# Load all required libraries
suppressPackageStartupMessages(library(tidyverse))
library(RSQLite)
library(dbplyr)
library(broom)
library(lmtest)
library(sandwich)
library(ggplot2)
library(kableExtra)
library(GRS.test)
library(slider)

# ── DATABASE CONNECTION ──────────────────────────────────────────────────────
db_path <- "/home/shared/data/tidy_finance.sqlite"
tidy_finance <- dbConnect(
  SQLite(),
  db_path,
  extended_types = TRUE
)

# ── STEP 2: FIND VARIABLE NAME ───────────────────────────────────────────────
colnames_signals <- tbl(tidy_finance, "crsp_monthly_signal") |>
  colnames()
grep("backlog|order", colnames_signals, value = TRUE, ignore.case = TRUE)

# ── STEP 3: LOAD DATA ────────────────────────────────────────────────────────
signal_raw <- tbl(tidy_finance, "crsp_monthly_signal") |>
  select(
    permno,
    month,
    ret_excess,
    mktcap,
    order_backlog_chg
  ) |>
  collect()

head(signal_raw)
dim(signal_raw)
sum(!is.na(signal_raw$order_backlog_chg))

# ── STEP 4: CLEAN DATA & DESCRIPTIVE STATISTICS ──────────────────────────────
signal_clean <- signal_raw |>
  filter(!is.na(order_backlog_chg)) |>
  filter(month >= as.Date("1971-01-01") &
           month <= as.Date("1999-12-31"))  # extended from 1998 to 1999

cat("Sample period:",
    format(min(signal_clean$month), "%Y-%m"), "-",
    format(max(signal_clean$month), "%Y-%m"), "\n")
cat("N. observations:", nrow(signal_clean), "\n")
cat("N. unique stocks:", n_distinct(signal_clean$permno), "\n")

summary_stats <- signal_clean |>
  summarise(
    N_obs    = n(),
    N_stocks = n_distinct(permno),
    Start    = min(month),
    End      = max(month),
    Mean     = mean(order_backlog_chg),
    SD       = sd(order_backlog_chg),
    Median   = median(order_backlog_chg),
    Pct_5    = quantile(order_backlog_chg, 0.05),
    Pct_95   = quantile(order_backlog_chg, 0.95),
    Min      = min(order_backlog_chg),
    Max      = max(order_backlog_chg)
  )

summary_stats |>
  kable(
    digits    = 4,
    caption   = "Descriptive Statistics: OrderBacklogChg (1971-1999)",
    col.names = c("N. Obs.", "N. Stocks", "Start", "End",
                  "Mean", "SD", "Median", "5th Pct", "95th Pct",
                  "Min", "Max")
  ) |>
  kable_styling(bootstrap_options = c("striped", "hover", "condensed"),
                full_width = FALSE)

# Note on portfolio construction
cat("\nNote on portfolio construction:\n")
cat("C&Z (2021) use equal-weighted quintile sorts (Q5 - Q1) as their default\n")
cat("reproduction method, which matches our implementation.\n")
cat("Baik & Ahn (2007) report significance via portfolio sort (p<0.01)\n")
cat("without specifying quintiles; C&Z's quintile approach is the standardised reproduction.\n")

signal_clean |>
  ggplot(aes(x = order_backlog_chg)) +
  geom_histogram(bins = 50, fill = "steelblue",
                 color = "white", alpha = 0.8) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  scale_x_continuous(limits = c(-1, 1)) +
  labs(
    title    = "Distribution of the OrderBacklogChg Signal",
    subtitle = "Sample 1971-1999, extreme values excluded from plot",
    x        = "Order Backlog Change",
    y        = "Frequency",
    caption  = "Source: Chen & Zimmermann (2021) / CRSP-Compustat"
  ) +
  theme_minimal()

# ── STEP 5: BUILD LONG-SHORT PORTFOLIO ───────────────────────────────────────
factor_returns <- signal_clean |>
  group_by(month) |>
  mutate(quintile = ntile(order_backlog_chg, 5)) |>
  ungroup() |>
  filter(quintile %in% c(1, 5)) |>
  group_by(month, quintile) |>
  summarise(
    ret_avg  = mean(ret_excess, na.rm = TRUE),
    n_stocks = n(),
    .groups  = "drop"
  ) |>
  pivot_wider(
    names_from   = quintile,
    values_from  = c(ret_avg, n_stocks),
    names_prefix = "q"
  ) |>
  mutate(factor_ret = ret_avg_q5 - ret_avg_q1)

head(factor_returns)

# ── STEP 5b: QUINTILE RETURNS TABLE ──────────────────────────────────────────
signal_clean |>
  group_by(month) |>
  mutate(quintile = ntile(order_backlog_chg, 5)) |>
  group_by(month, quintile) |>
  summarise(avg_ret = mean(ret_excess, na.rm = TRUE), .groups = "drop") |>
  group_by(quintile) |>
  summarise(
    MeanRet = round(mean(avg_ret) * 100, 3),
    Tstat   = round(mean(avg_ret) / (sd(avg_ret) / sqrt(n())), 2)
  ) |>
  kable(caption = "Mean Monthly Excess Returns by Quintile, 1971 to 1999",
        col.names = c("Quintile", "Mean Return (pct/month)", "T-Statistic")) |>
  kable_styling(bootstrap_options = c("striped", "hover"))

# ── STEP 6: MEAN RETURN AND T-STAT ───────────────────────────────────────────
mean_ret <- mean(factor_returns$factor_ret, na.rm = TRUE)
sd_ret   <- sd(factor_returns$factor_ret, na.rm = TRUE)
n_months <- nrow(factor_returns)
t_stat   <- mean_ret / (sd_ret / sqrt(n_months))

cat("=== REPLICATION RESULTS ===\n")
cat("Monthly Mean Return:", round(mean_ret * 100, 2), "%\n")
cat("T-statistic:        ", round(t_stat, 2), "\n")
cat("N. months:          ", n_months, "\n")
cat("\n=== BENCHMARK CHEN & ZIMMERMANN (2021) ===\n")
cat("Expected Mean Return: 0.38 %\n")
cat("Expected T-stat:      2.49\n")
cat("Expected N. months:   337\n")

tibble(
  Metric            = c("Mean Return (%)", "T-statistic", "N. Months", "Sample"),
  `C&Z (2021)`      = c(0.38, 2.49, 37, "1971-1999"),
  `Our Replication` = c(round(mean_ret * 100, 2),
                        round(t_stat, 2),
                        n_months,
                        "1971-1999")
) |>
  kable(caption = "Replication vs. Chen & Zimmermann (2021), Table 2") |>
  kable_styling(bootstrap_options = c("striped", "hover"))

# ── STEP 7: CUMULATIVE RETURN PLOT ───────────────────────────────────────────
factor_returns |>
  mutate(cum_ret = cumprod(1 + factor_ret) - 1) |>
  ggplot(aes(x = month, y = cum_ret)) +
  geom_line(color = "steelblue", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(
    title    = "Cumulative Return of the OrderBacklogChg Factor",
    subtitle = "Long Q5 - Short Q1, Equal-Weighted, 1971-1999",
    x        = "Date",
    y        = "Cumulative Return",
    caption  = "Source: Chen & Zimmermann (2021) / CRSP-Compustat"
  ) +
  theme_minimal()

# ── STEP 8: FACTOR MODEL REGRESSIONS ─────────────────────────────────────────
ff3 <- tbl(tidy_finance, "factors_ff3_monthly") |>
  collect() |>
  rename(month = date) |>
  mutate(month = as.Date(month)) |>
  filter(month >= as.Date("1971-01-01"),
         month <= as.Date("1999-12-31"))  # extended

ff_mom <- tbl(tidy_finance, "factors_momentum_monthly") |>
  collect() |>
  rename(month = date) |>
  mutate(month = as.Date(month)) |>
  filter(month >= as.Date("1971-01-01"),
         month <= as.Date("1999-12-31"))  # extended

reg_data <- factor_returns |>
  select(month, factor_ret) |>
  left_join(ff3, by = "month") |>
  left_join(ff_mom, by = "month")

capm    <- lm(factor_ret ~ mkt_excess, data = reg_data)
ff3_reg <- lm(factor_ret ~ mkt_excess + smb + hml, data = reg_data)
ff4_reg <- lm(factor_ret ~ mkt_excess + smb + hml + mom, data = reg_data)

get_alpha <- function(model, model_name) {
  coeftest(model, vcov = NeweyWest(model, lag = 3)) |>
    tidy() |>
    filter(term == "(Intercept)") |>
    mutate(Model = model_name) |>
    select(Model, Alpha = estimate, `t-stat` = statistic,
           `p-value` = p.value)
}

bind_rows(
  get_alpha(capm,    "CAPM"),
  get_alpha(ff3_reg, "FF3"),
  get_alpha(ff4_reg, "FF-C4")
) |>
  mutate(
    Alpha     = round(Alpha * 100, 3),
    `t-stat`  = round(`t-stat`, 2),
    `p-value` = round(`p-value`, 3),
    Significant = case_when(
      `p-value` < 0.01 ~ "***",
      `p-value` < 0.05 ~ "**",
      `p-value` < 0.10 ~ "*",
      TRUE ~ ""
    )
  ) |>
  kable(caption = "Alpha of OrderBacklogChg Factor Against Factor Models") |>
  kable_styling(bootstrap_options = c("striped", "hover"))

# ── STEP 8b: FULL FF-C4 COEFFICIENTS ─────────────────────────────────────────
ct_ff4 <- coeftest(ff4_reg, vcov = NeweyWest(ff4_reg, lag = 3))
as.data.frame(unclass(ct_ff4)) |>
  setNames(c("Estimate", "SE", "Tval", "Pval")) |>
  rownames_to_column("Factor") |>
  mutate(
    Factor   = recode(Factor,
                      "(Intercept)" = "Alpha", "mkt_excess" = "Market",
                      "smb" = "SMB", "hml" = "HML", "mom" = "MOM"),
    Estimate = round(Estimate * 100, 3),
    SE       = round(SE * 100, 3),
    Tval     = round(Tval, 2),
    Pval     = round(Pval, 4),
    Sig      = case_when(Pval < 0.001 ~ "***", Pval < 0.01 ~ "**",
                         Pval < 0.05  ~ "*",   Pval < 0.10 ~ ".", TRUE ~ "")
  ) |>
  kable(caption = "Full FF-C4 Regression, Dependent Variable: Long-Short Return",
        col.names = c("Factor", "Estimate (pct)", "SE", "t-stat", "p-value", "Sig")) |>
  kable_styling(bootstrap_options = c("striped", "hover"))

# ── STEP 9: GRS TEST ─────────────────────────────────────────────────────────
ind30 <- tbl(tidy_finance, "industries_30_ff_monthly") |>
  collect() |>
  rename(month = date) |>
  filter(month >= as.Date("1971-01-01"),
         month <= as.Date("1999-12-31"))  # extended

grs_data <- ind30 |>
  left_join(reg_data, by = "month") |>
  drop_na()

ind_names  <- colnames(ind30)[-1]
ind_excess <- grs_data |>
  mutate(across(all_of(ind_names), ~ . - risk_free))

R_matrix <- ind_excess |>
  select(all_of(ind_names)) |>
  as.matrix()

F_matrix_ff4 <- grs_data |>
  select(mkt_excess, smb, hml, mom) |>
  as.matrix()

F_matrix_aug <- grs_data |>
  select(mkt_excess, smb, hml, mom, factor_ret) |>
  as.matrix()

grs_ff4 <- GRS.test(R_matrix, F_matrix_ff4)
grs_aug <- GRS.test(R_matrix, F_matrix_aug)

tibble(
  Model        = c("FF-C4", "FF-C4 + OrderBacklogChg"),
  `GRS F-stat` = c(as.numeric(grs_ff4$GRS.stat),
                   as.numeric(grs_aug$GRS.stat)),
  `p-value`    = c(as.numeric(grs_ff4$GRS.pval),
                   as.numeric(grs_aug$GRS.pval)),
  `Avg Alpha`  = c(mean(grs_ff4$coef[, "intercept"]),
                   mean(grs_aug$coef[, "intercept"]))
) |>
  mutate(
    `GRS F-stat` = round(`GRS F-stat`, 3),
    `p-value`    = round(`p-value`, 3),
    `Avg Alpha`  = round(`Avg Alpha` * 100, 4)
  ) |>
  kable(caption = "GRS Test: FF-C4 vs Augmented Model (30 Industry Portfolios)") |>
  kable_styling(bootstrap_options = c("striped", "hover"))

# ── STEP 10: FACTOR COMPETITION ──────────────────────────────────────────────
reg_our_on_ff4  <- lm(factor_ret ~ mkt_excess + smb + hml + mom,
                      data = reg_data)
reg_mkt_on_our  <- lm(mkt_excess ~ factor_ret, data = reg_data)
reg_smb_on_our  <- lm(smb ~ factor_ret, data = reg_data)
reg_hml_on_our  <- lm(hml ~ factor_ret, data = reg_data)
reg_mom_on_our  <- lm(mom ~ factor_ret, data = reg_data)

get_competition <- function(model, model_name) {
  nw <- coeftest(model, vcov = NeweyWest(model, lag = 3)) |> tidy()
  tibble(
    Model          = model_name,
    Alpha          = round(nw$estimate[1] * 100, 3),
    `t-stat Alpha` = round(nw$statistic[1], 2),
    R2             = round(summary(model)$r.squared, 3)
  )
}

bind_rows(
  get_competition(reg_our_on_ff4, "OrderBacklogChg ~ FF-C4"),
  get_competition(reg_mkt_on_our, "MKT ~ OrderBacklogChg"),
  get_competition(reg_smb_on_our, "SMB ~ OrderBacklogChg"),
  get_competition(reg_hml_on_our, "HML ~ OrderBacklogChg"),
  get_competition(reg_mom_on_our, "MOM ~ OrderBacklogChg")
) |>
  kable(caption = "Factor Competition: OrderBacklogChg vs FF-C4 Factors") |>
  kable_styling(bootstrap_options = c("striped", "hover"))

# ── STEP 10b: CORRELATION MATRIX ─────────────────────────────────────────────
cor_df <- reg_data |>
  select(factor_ret, mkt_excess, smb, hml, mom) |>
  cor(use = "complete.obs") |>
  round(3)
rownames(cor_df) <- colnames(cor_df) <- c("Signal", "Market", "SMB", "HML", "MOM")

cor_df |>
  kable(caption = "Pairwise Correlations: Signal vs FF-C4 Factors, 1971 to 1999") |>
  kable_styling(bootstrap_options = c("striped", "hover"))

# ── STEP 11: FAMA-MACBETH REGRESSIONS (VOLUNTARY) ────────────────────────────
fmb_data <- signal_clean |>
  arrange(permno, month) |>
  group_by(permno) |>
  mutate(ret_next = lead(ret_excess)) |>
  ungroup() |>
  filter(!is.na(ret_next), !is.na(order_backlog_chg))

fmb_simple <- fmb_data |>
  group_by(month) |>
  summarise(
    gamma_1 = coef(lm(ret_next ~ order_backlog_chg))[2],
    .groups = "drop"
  )

fmb_mean   <- mean(fmb_simple$gamma_1)
fmb_nw     <- lm(gamma_1 ~ 1, data = fmb_simple)
fmb_tstat  <- coeftest(fmb_nw,
                       vcov = NeweyWest(fmb_nw, lag = 3))[1, 3]

cat("=== FAMA-MACBETH SIMPLE REGRESSION ===\n")
cat("gamma_1 (risk premium):", round(fmb_mean * 100, 4), "%\n")
cat("t-stat (Newey-West):   ", round(fmb_tstat, 2), "\n")

ff3_for_beta <- tbl(tidy_finance, "factors_ff3_monthly") |>
  collect() |>
  rename(month = date) |>
  mutate(month = as.Date(month))

beta_data <- signal_clean |>
  left_join(ff3_for_beta, by = "month") |>
  arrange(permno, month) |>
  group_by(permno) |>
  mutate(
    beta_mkt = slide_dbl(
      .x = cur_data(),
      .f = ~ if (nrow(.x) < 24) NA_real_ else
        coef(lm(ret_excess ~ mkt_excess, data = .x))[2],
      .before = 35,
      .complete = TRUE
    )
  ) |>
  ungroup()

fmb_ext_data <- fmb_data |>
  left_join(
    beta_data |> select(permno, month, beta_mkt),
    by = c("permno", "month")
  ) |>
  filter(!is.na(beta_mkt))

fmb_extended <- fmb_ext_data |>
  group_by(month) |>
  summarise(
    gamma_1 = coef(lm(ret_next ~ order_backlog_chg + beta_mkt))[2],
    .groups = "drop"
  )

fmb_ext_mean  <- mean(fmb_extended$gamma_1)
fmb_ext_model <- lm(gamma_1 ~ 1, data = fmb_extended)
fmb_ext_tstat <- coeftest(fmb_ext_model,
                          vcov = NeweyWest(fmb_ext_model, lag = 3))[1, 3]

cat("\n=== FAMA-MACBETH EXTENDED REGRESSION ===\n")
cat("gamma_1 (residual premium):", round(fmb_ext_mean * 100, 4), "%\n")
cat("t-stat (Newey-West):       ", round(fmb_ext_tstat, 2), "\n")


fmb_simple |>
  arrange(month) |>
  mutate(
    rolling_gamma = slide_dbl(
      gamma_1,
      mean,
      .before = 35,
      .complete = TRUE
    )
  ) |>
  filter(!is.na(rolling_gamma)) |>
  ggplot(aes(x = month, y = rolling_gamma * 100)) +
  geom_line(color = "steelblue", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(
    title    = "Rolling 36-Month Risk Premium (γ₁) Over Time",
    subtitle = "Fama-MacBeth Cross-Sectional Regression, 1971-1999",
    x        = "Date",
    y        = "γ₁ (% per month)",
    caption  = "Source: Chen & Zimmermann (2021) / CRSP-Compustat"
  ) +
  theme_minimal()

# ── STEP 11b: FMB EXTENDED WITH FF3 BETAS ────────────────────────────────────
ff3_betas <- signal_clean |>
  left_join(ff3_for_beta, by = "month") |>
  arrange(permno, month) |>
  group_by(permno) |>
  mutate(
    beta_smb = slide_dbl(
      .x = cur_data(),
      .f = ~ if (nrow(.x) < 24) NA_real_
      else coef(lm(ret_excess ~ mkt_excess + smb + hml, data = .x))[3],
      .before = 35, .complete = TRUE
    ),
    beta_hml = slide_dbl(
      .x = cur_data(),
      .f = ~ if (nrow(.x) < 24) NA_real_
      else coef(lm(ret_excess ~ mkt_excess + smb + hml, data = .x))[4],
      .before = 35, .complete = TRUE
    )
  ) |>
  ungroup()

fmb_ff4_data <- fmb_ext_data |>
  left_join(ff3_betas |> select(permno, month, beta_smb, beta_hml),
            by = c("permno", "month")) |>
  filter(!is.na(beta_smb), !is.na(beta_hml))

fmb_ff4 <- fmb_ff4_data |>
  group_by(month) |>
  summarise(
    gamma_1 = coef(lm(ret_next ~ order_backlog_chg + beta_mkt + beta_smb + beta_hml))[2],
    .groups = "drop"
  )

fmb_ff4_mean  <- mean(fmb_ff4$gamma_1)
fmb_ff4_model <- lm(gamma_1 ~ 1, data = fmb_ff4)
fmb_ff4_tstat <- coeftest(fmb_ff4_model,
                          vcov = NeweyWest(fmb_ff4_model, lag = 3))[1, 3]

# Updated summary table with all 3 FMB models
tibble(
  Model = c("Simple: Signal only",
            "Extended: Signal + Market Beta",
            "Extended: Signal + FF3 Betas"),
  gamma_1 = c(round(fmb_mean * 100, 4),
              round(fmb_ext_mean * 100, 4),
              round(fmb_ff4_mean * 100, 4)),
  tstat   = c(round(fmb_tstat, 2),
              round(fmb_ext_tstat, 2),
              round(fmb_ff4_tstat, 2)),
  Sig     = c(ifelse(abs(fmb_tstat) > 1.96, "Yes", "No"),
              ifelse(abs(fmb_ext_tstat) > 1.96, "Yes", "No"),
              ifelse(abs(fmb_ff4_tstat) > 1.96, "Yes", "No"))
) |>
  kable(caption = "Fama-MacBeth Risk Premium Estimates, 1971 to 1999",
        col.names = c("Model", "gamma1 (pct/month)", "t-stat NW", "Sig at 5pct")) |>
  kable_styling(bootstrap_options = c("striped", "hover"))
