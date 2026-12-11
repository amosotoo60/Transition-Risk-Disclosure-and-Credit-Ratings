# =============================================================================
# Transition-Risk Disclosure and Credit Ratings — Econometric Analysis
# MSc Thesis, Ca' Foscari University of Venice (Amos Otoo, 2026)
#
# Run from the repository root (open Sustainability_Disclosure_Codes.Rproj).
# Inputs:
#   data/trdi_panel_df.xlsx            TRDI scores (output of 01_text_mining_trdi.R)
#   data/credit_rating_esg_data.xlsx   Credit outlooks + controls, sheet "Panel data"
#                                      (Bloomberg; licensed, not included in the repo)
# Outputs:
#   figures/*.pdf                      Descriptive and predicted-probability plots
#   output/*.tex                       Regression tables (if stargazer is installed)
# =============================================================================

# ---- 0. Packages ------------------------------------------------------------
library(dplyr)
library(readxl)
library(MASS)       # polr: ordered logit / probit
library(psych)      # describe()
library(purrr)
library(ggplot2)
library(ggeffects)  # predicted probabilities
library(sandwich)   # robust standard errors
library(lmtest)

# Optional packages: the script runs without them and skips the related steps
has_erer      <- requireNamespace("erer", quietly = TRUE)       # ocME(): marginal effects for polr
has_margins   <- requireNamespace("margins", quietly = TRUE)    # AMEs for binary models
has_brant     <- requireNamespace("brant", quietly = TRUE)      # parallel-lines test
has_stargazer <- requireNamespace("stargazer", quietly = TRUE)  # LaTeX tables

dir.create("figures", showWarnings = FALSE)
dir.create("output",  showWarnings = FALSE)

# ---- 1. Load and merge data -------------------------------------------------
fix_names <- function(x) dplyr::recode(x, "Iberbrola" = "Iberdrola")

panel_data <- read_excel("data/credit_rating_esg_data.xlsx", sheet = "Panel data") %>%
  mutate(Company = fix_names(Company))

trdi_panel <- read_excel("data/trdi_panel_df.xlsx") %>%
  mutate(Company = fix_names(Company))

final_panel <- left_join(panel_data, trdi_panel, by = c("Company", "Year"))

cat("Firms:", n_distinct(final_panel$Company),
    "| Years:", n_distinct(final_panel$Year),
    "| Observations:", nrow(final_panel), "\n")
print(table(final_panel$Company, final_panel$Year))   # panel balance check

# ---- 2. Variable construction -----------------------------------------------
final_panel <- final_panel %>%
  mutate(
    Sector_Group = case_when(
      Sector %in% c("Utilities", "Energy", "Chemicals") ~ "Energy_Intensive",
      Sector %in% c("Industrials", "Materials")          ~ "Industrial",
      Sector %in% c("Financial Services")                ~ "Financial_Services",
      TRUE                                               ~ "Other"
    ),
    ESG_Group = case_when(
      Company %in% c("Evonik", "Iberdrola", "ENEL", "KEMIRA", "CocaCola")  ~ "Top",
      Company %in% c("PUBLICIS", "Experian", "ADIDAS", "Orlen", "Alfa")    ~ "Average",
      TRUE                                                                 ~ "Low"
    ),
    ESG_Group      = factor(ESG_Group, levels = c("Low", "Average", "Top")),
    Sector_Group   = factor(Sector_Group),
    Region         = factor(Region),
    TRDI_Total_Log = log10(TRDI_Total),
    Firm_size_Log  = log10(Firm_size),
    # Numeric outlook (-1 = negative, 0 = stable, 1 = positive) for descriptives
    Outlook_num    = as.numeric(as.character(Credit_outlook)),
    # Ordered factor for ordered-response models
    Credit_outlook = factor(Outlook_num, levels = c(-1, 0, 1), ordered = TRUE),
    # Binary outcomes for robustness checks
    Outlook_Change   = as.integer(Outlook_num != 0),
    Negative_Outlook = as.integer(Outlook_num == -1),
    Positive_Outlook = as.integer(Outlook_num == 1)
  )

# ---- 3. Descriptive statistics ----------------------------------------------
desc_vars <- c("Outlook_num", "TRDI_Total", "TRDI_Total_Log", "Firm_size",
               "GDP_Growth", "Inflation", "GHG_Intensity")
desc_stats <- psych::describe(final_panel[, desc_vars])
print(desc_stats[, c("n", "mean", "sd", "median", "min", "max", "skew", "kurtosis")])

trdi_summary <- function(df, group) {
  df %>%
    group_by({{ group }}) %>%
    summarise(N = n(),
              mean   = mean(TRDI_Total, na.rm = TRUE),
              sd     = sd(TRDI_Total, na.rm = TRUE),
              median = median(TRDI_Total, na.rm = TRUE),
              min    = min(TRDI_Total, na.rm = TRUE),
              max    = max(TRDI_Total, na.rm = TRUE),
              .groups = "drop") %>%
    arrange(desc(mean))
}
print(trdi_summary(final_panel, ESG_Group))      # Table 4.3
print(trdi_summary(final_panel, Sector_Group))   # Table 4.4
print(prop.table(table(final_panel$Credit_outlook)))  # Table 4.5

# Figures 4.1–4.3
p_scatter <- ggplot(final_panel, aes(TRDI_Total, Outlook_num)) +
  geom_jitter(height = 0.1, width = 0, alpha = 0.6) +
  labs(x = "TRDI Total", y = "Credit Outlook", title = "TRDI vs Credit Outlook") +
  theme_minimal()
ggsave("figures/scatter_TRDI_credit.pdf", p_scatter, width = 6, height = 4)

p_box <- ggplot(final_panel, aes(Credit_outlook, TRDI_Total, fill = Credit_outlook)) +
  geom_boxplot() +
  scale_fill_manual(values = c("-1" = "red", "0" = "grey", "1" = "green"), guide = "none") +
  labs(x = "Outlook (-1 = Negative, 0 = Stable, 1 = Positive)",
       y = "Disclosure Score (TRDI)", title = "TRDI Scores by Credit Outlook") +
  theme_minimal()
ggsave("figures/boxplot_TRDI_credit.pdf", p_box, width = 8, height = 6)

pdf("figures/qq_plot_TRDI.pdf", width = 6, height = 5)
qqnorm(final_panel$TRDI_Total); qqline(final_panel$TRDI_Total)
dev.off()

print(shapiro.test(final_panel$TRDI_Total))
print(shapiro.test(final_panel$TRDI_Total_Log))

# ---- 4. Correlation analysis ------------------------------------------------
print(cor.test(final_panel$TRDI_Total_Log, final_panel$Outlook_num,
               method = "spearman", exact = FALSE))

spearman_by <- function(df, group, x = "TRDI_Total") {
  df %>%
    group_by({{ group }}) %>%
    summarise(test = list(cor.test(.data[[x]], Outlook_num,
                                   method = "spearman", exact = FALSE)),
              N = n(), .groups = "drop") %>%
    mutate(Spearman_rho = map_dbl(test, ~ unname(.x$estimate)),
           p_value      = map_dbl(test, ~ .x$p.value)) %>%
    dplyr::select(-test)
}
print(spearman_by(final_panel, ESG_Group))      # Table 4.6
print(spearman_by(final_panel, Sector_Group))   # Table 4.7

print(round(cor(final_panel[, c("TRDI_Total", "Firm_size", "GDP_Growth",
                                 "Inflation", "GHG_Intensity")],
                use = "complete.obs", method = "spearman"), 3))   # Table 4.8

# ---- 5. Baseline ordered logit (Table 4.9) ----------------------------------
f_base <- Credit_outlook ~ TRDI_Total_Log + Firm_size_Log + Inflation +
  GDP_Growth + ESG_Group + GHG_Intensity + Region

ologit_base <- polr(f_base, data = final_panel, method = "logistic", Hess = TRUE)
summary(ologit_base)

coef_table <- function(model) {
  ct <- coef(summary(model))
  ct <- ct[!grepl("\\|", rownames(ct)), , drop = FALSE]   # drop cut-points
  p  <- 2 * pnorm(abs(ct[, "t value"]), lower.tail = FALSE)
  data.frame(Estimate = ct[, "Value"], Std.Error = ct[, "Std. Error"],
             z = ct[, "t value"], p.value = p)
}
print(round(coef_table(ologit_base), 3))

# Marginal effects (Table 4.10)
if (has_erer) print(erer::ocME(ologit_base))

# Predicted probabilities by TRDI and ESG group (Figure 4.4)
pred_base <- ggpredict(ologit_base, terms = c("TRDI_Total_Log [all]", "ESG_Group"))
p_pred <- plot(pred_base) +
  labs(title = "Predicted Probability of Credit Outlook",
       x = "Transition Risk Disclosure (log)", y = "Probability")
ggsave("figures/predicted_probabilities.pdf", p_pred, width = 9, height = 5)

# Economic size: probabilities at the 25th vs 75th percentile of TRDI
q_trdi   <- quantile(final_panel$TRDI_Total_Log, c(0.25, 0.75), na.rm = TRUE)
nd_low   <- mutate(final_panel, TRDI_Total_Log = q_trdi[1])
nd_high  <- mutate(final_panel, TRDI_Total_Log = q_trdi[2])
delta_pr <- colMeans(predict(ologit_base, nd_high, type = "probs") -
                     predict(ologit_base, nd_low,  type = "probs"))
cat("\nChange in outcome probabilities, TRDI 25th -> 75th percentile:\n")
print(round(delta_pr, 3))

# Parallel-lines (proportional odds) assumption
if (has_brant) print(brant::brant(ologit_base))

# ---- 6. Robustness checks ---------------------------------------------------
# 6a. TRDI in levels instead of logs (Tables 4.11–4.12)
f_levels      <- update(f_base, . ~ . - TRDI_Total_Log + TRDI_Total)
ologit_levels <- polr(f_levels, data = final_panel, method = "logistic", Hess = TRUE)
print(round(coef_table(ologit_levels), 3))
if (has_erer) print(erer::ocME(ologit_levels))

# 6b. Ordered probit
oprobit_base <- polr(f_base, data = final_panel, method = "probit", Hess = TRUE)
print(round(coef_table(oprobit_base), 3))

# 6c. Binary models with HC3 robust standard errors (Table 4.13)
f_bin <- ~ TRDI_Total + Firm_size_Log + Inflation + GDP_Growth +
  ESG_Group + GHG_Intensity + Region

fit_binary <- function(outcome, link) {
  glm(update(f_bin, as.formula(paste(outcome, "~ ."))),
      data = final_panel, family = binomial(link = link))
}
binary_models <- list(
  change_logit    = fit_binary("Outlook_Change",   "logit"),
  change_probit   = fit_binary("Outlook_Change",   "probit"),
  negative_logit  = fit_binary("Negative_Outlook", "logit"),
  positive_logit  = fit_binary("Positive_Outlook", "logit")
)
for (nm in names(binary_models)) {
  cat("\n====", nm, "====\n")
  print(coeftest(binary_models[[nm]], vcov = vcovHC(binary_models[[nm]], type = "HC3")))
  if (has_margins) print(summary(margins::margins(binary_models[[nm]])))
}

# 6d. Pillar-level disclosure (ordered probit)
oprobit_pillars <- polr(
  Credit_outlook ~ TRDI_Governance + TRDI_Strategy + TRDI_RiskManagement +
    TRDI_MetricsTargets + Firm_size_Log + Sector_Group + GDP_Growth + Inflation + Region,
  data = final_panel, method = "probit", Hess = TRUE
)
print(round(coef_table(oprobit_pillars), 3))

# 6e. Heterogeneity: TRDI x sector interaction
oprobit_sector <- polr(
  Credit_outlook ~ TRDI_Total * Sector_Group + Firm_size_Log +
    GDP_Growth + Inflation + GHG_Intensity,
  data = final_panel, method = "probit", Hess = TRUE
)
print(round(coef_table(oprobit_sector), 3))

# ---- 7. Export tables -------------------------------------------------------
if (has_stargazer) {
  stargazer::stargazer(
    ologit_base, ologit_levels, oprobit_base,
    type = "latex", out = "output/ordered_models.tex",
    title = "Ordered Response Models: Transition Risk Disclosure and Credit Outlook",
    column.labels = c("Logit (log TRDI)", "Logit (TRDI levels)", "Probit (log TRDI)"),
    dep.var.labels = "Credit Outlook",
    star.cutoffs = c(0.1, 0.05, 0.01)
  )
}

cat("\nDone. Figures saved in figures/, tables in output/.\n")
