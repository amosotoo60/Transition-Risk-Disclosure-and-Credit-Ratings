library(dplyr)
library(MASS)      # ordered logit / probit
library(psych)     # correlations
library(plm)       # panel models
library(readxl)
library(psych)
library(purrr)
library(ggeffects)
library(margins)


Panel_data =  read_excel("data/credit_rating_esg_data.xlsx", sheet = "Panel data")
str(Panel_data)

trdi_panel_df = read_excel("data/trdi_panel_df.xlsx")
str(trdi_panel_df)

final_panel <- left_join(Panel_data, trdi_panel_df,
                         by = c("Company", "Year"))


final_panel <- pdata.frame(final_panel, index = c("Company", "Year"))
str(final_panel)

#View(Panel_data)
table(Panel_data$Credit_outlook)

final_panel <- final_panel %>%
  dplyr::mutate(
    Sector_Group = dplyr::case_when(
      Sector %in% c("Utilities", "Energy", "Chemicals") ~ "Energy_Intensive",
      Sector %in% c("Industrials", "Materials") ~ "Industrial",
      Sector %in% c("Financial Services") ~ "Financial_Services",
      TRUE ~ "Other"
    )
  )



final_panel <- final_panel %>%
  mutate(
    ESG_Group = case_when(
      Company %in% c("Evonik", "Iberbrola", "ENEL", "KEMIRA", "CocaCola" ) ~ "Top",
      Company %in% c("PUBLICIS", "Experian","ADIDAS", "Orlen", "Alfa") ~ "Average",
      TRUE ~ "Low"
    )
  )

final_panel$ESG_Group <- factor(
  final_panel$ESG_Group,
  levels = c("Low", "Average", "Top")
)


#table(final_panel$ESG_Group)

table(final_panel$Sector_Group)


final_panel <- final_panel %>%
  mutate(
    TRDI_Total_s = scale(TRDI_Total),
    Firm_size_s = scale(log(Firm_size)),
    GDP_Growth_s = scale(GDP_Growth),
    Inflation_s = scale(Inflation),
    GHG_Intensity_s = scale(GHG_Intensity)
  )

final_panel$TRDI_Total_Log <- log10(final_panel$TRDI_Total)
final_panel$Firm_size_Log <- log10(final_panel$Firm_size)





# Descriptive Analysis 

# Structure & summary
summary(final_panel)

# Number of firms and years
length(unique(final_panel$Company))
length(unique(final_panel$Year))

# Panel balance check
table(final_panel$Company, final_panel$Year)


# Descriptive Statistics (Key Variables)
desc_stats = describe(
  final_panel[, c( "Credit_outlook", 
    "TRDI_Total", "TRDI_Total_Log", "Firm_size_Log", "GDP_Growth",
    "Inflation", "GHG_Intensity"
  )]
)

desc_stats <- desc_stats[, c("n", "mean", "sd", "median", "min", "max", "skew", "kurtosis", "se")]

# 3. Print the clean table
print(desc_stats)


final_panel %>%
  group_by(ESG_Group) %>%
  summarise(
    # 1. Calculate the specific stats for TRDI
    
    mean   = mean(TRDI_Total, na.rm = TRUE),
    sd     = sd(TRDI_Total, na.rm = TRUE),
    median = median(TRDI_Total, na.rm = TRUE),
    min    = min(TRDI_Total, na.rm = TRUE),
    max    = max(TRDI_Total, na.rm = TRUE),
    se     = sd(TRDI_Total, na.rm = TRUE) / sqrt(n()), 
  ) %>% arrange(desc(mean)) 


final_panel %>%
  group_by(Sector_Group) %>%
  summarise(
    # 1. Calculate the specific stats for TRDI
    N = n(), 
    mean   = mean(TRDI_Total, na.rm = TRUE),
    sd     = sd(TRDI_Total, na.rm = TRUE),
    median = median(TRDI_Total, na.rm = TRUE),
    min    = min(TRDI_Total, na.rm = TRUE),
    max    = max(TRDI_Total, na.rm = TRUE),
    se     = sd(TRDI_Total, na.rm = TRUE) / sqrt(n()), 
  ) %>% arrange(desc(mean)) 


# Graph 
library(ggplot2)
Graph1 = ggplot(final_panel, aes(x = TRDI_Total, y = Credit_outlook)) +
  geom_jitter(height = 0.1, width = 0, alpha = 0.6) +
  labs(
    x = "TRDI Total",
    y = "Credit Outlook",
    title = "TRDI vs Credit Outlook"
  ) +
  theme_minimal()

ggsave("scatter_TRDI_credit.pdf", plot = Graph1, width = 6, height = 4)



# 2. Visualize it (This will be your main result)

pdf("boxplot_TRDI_credit.pdf", width = 8, height = 6)

Graph2 = boxplot(TRDI_Total ~ Credit_outlook, data = final_panel,
        main = "TRDI Scores by Credit Outlook",
        xlab = "Outlook (-1=Neg, 0=Stb, 1=Pos)",
        ylab = "Disclosure Score (TRDI)",
        col = c("red", "grey", "green"))

ggsave("boxplot_TRDI_credit.pdf", plot = Graph2, width = 8, height = 6)


dev.off()

# Credit outlook distribution

prop.table(table(final_panel$Credit_outlook))


# Distribution & Normality Tests
hist(final_panel$TRDI_Total, breaks = 20,
    main = "Distribution of TRDI Index", xlab = "TRDI Index")



qqnorm(final_panel$TRDI_Total)
qqline(final_panel$TRDI_Total)

qqnorm(final_panel$TRDI_Total_Log)
qqline(final_panel$TRDI_Total_Log)

hist(final_panel$Firm_size)

hist(final_panel$GHG_Intensity)


# Check normality

shapiro.test(final_panel$TRDI_Total)

shapiro.test(final_panel$TRDI_Total_Log)



shapiro.test(final_panel$Firm_size)


shapiro.test(final_panel$Firm_size_s)


  # Check if it fixed the normality
#shapiro.test(Sample_final_panel$sqrt_TRDI)

#shapiro.test(Sample_final_panel$Firm_size)





# Correlation Analysis 
cor.test(
  final_panel$TRDI_Total_Log,
  final_panel$Credit_outlook,
  method = "spearman", use = "complete.obs"
)



final_panel %>%
  group_by(Sector_Group) %>%
  summarise(
    Spearman_rho = cor(TRDI_Total, Credit_outlook,
                       method = "spearman",
                       use = "complete.obs"),
    N = n()
  )


t.test(Credit_outlook ~ (TRDI_Total > median(TRDI_Total)), data = final_panel)


# ESG_Group

final_panel %>%
  group_by(ESG_Group) %>%
  dplyr::summarise(
    cor_test = list(cor.test(TRDI_Total, Credit_outlook, method = "spearman")),
    .groups = 'drop'
  ) %>%
  mutate(
    Spearman_rho = map_dbl(cor_test, ~.$estimate),
    p_value = map_dbl(cor_test, ~.$p.value)
  ) %>%
  dplyr::select(ESG_Group, Spearman_rho, p_value)


# Sector_Group

final_panel %>%
  group_by(Sector_Group) %>%
  dplyr::summarise(
    cor_test = list(cor.test(TRDI_MetricsTargets, Credit_outlook, method = "spearman")),
    .groups = 'drop'
  ) %>%
  mutate(
    Spearman_rho = map_dbl(cor_test, ~.$estimate),
    p_value = map_dbl(cor_test, ~.$p.value)
  ) %>%
  dplyr::select(Sector_Group, Spearman_rho, p_value)


vars <- final_panel[, c(
  "TRDI_Total", "Firm_size",
  "GDP_Growth", "Inflation", "GHG_Intensity"
)]

cor(vars, use = "complete.obs", method = "spearman")





# Panel Analysis -- #Logistic or logit 

 


#Ordered & Probit (-1,0,1)
final_panel$Credit_outlook <- factor(
  final_panel$Credit_outlook,
  levels = c(-1, 0, 1),
  ordered = TRUE
)


library(erer)
ordered_model <- polr(
  Credit_outlook ~ TRDI_Total_Log + Inflation + Firm_size_Log  
     + GDP_Growth + ESG_Group + GHG_Intensity + Region,
  data = final_panel,
  method = "logistic",
  Hess = TRUE
)
 summary(ordered_model)
 
 me_results <- ocME(ordered_model)
 print(me_results)

 ame <- margins(ordered_model)
 summary(ame)

 plot(ggpredict(ordered_model, terms = c("TRDI_Total_Log[all]", "ESG_Group")))
 
 library(ggeffects)
 
 ordered_model <- polr(
   Credit_outlook ~ TRDI_Total_Log*Sector_Group + Inflation + Firm_size_Log  
   + GDP_Growth + ESG_Group + GHG_Intensity + Region,
   data = final_panel,
   method = "logistic",
   Hess = TRUE
 )
 summary(ordered_model)
 
 # 1. Define the means of your numeric control variables
 # (This prevents the "different types" error)
 my_conditions <- list(
   Inflation     = mean(final_panel$Inflation, na.rm = TRUE),
   GDP_Growth    = mean(final_panel$GDP_Growth, na.rm = TRUE),
   GHG_Intensity = mean(final_panel$GHG_Intensity, na.rm = TRUE),
   Firm_size_Log = mean(final_panel$Firm_size_Log, na.rm = TRUE)
 )
 
 # 2. Run ggpredict with these specific conditions
 plot_data <- ggpredict(
   ordered_model, 
   terms = c("TRDI_Total_Log [all]", "ESG_Group"), 
   condition = my_conditions
 )
 
 # 3. Plot it
 plot(plot_data) + 
   labs(
     title = "Predicted Probability of Credit Outlook",
     y = "Probability",
     x = "Transition Risk Disclosure (Log)"
   )

 
 # Robustness Check
 
 ordered_model <- polr(
   Credit_outlook ~ TRDI_Total + Inflation + Firm_size_Log  
   + GDP_Growth + ESG_Group + GHG_Intensity + Region,
   data = final_panel,
   method = "logistic",
   Hess = TRUE
 )
 summary(ordered_model)
 
 me_results <- ocME(ordered_model)
 print(me_results)

 # Probit
Probit_regres <- polr(
  Credit_outlook ~ TRDI_Total_Log + Inflation + Firm_size_Log  
  + GDP_Growth + ESG_Group + GHG_Intensity + Region,
  data = final_panel,
  method = "probit",
  Hess = TRUE
)

summary(Probit_regres)

# Check Region (The most likely suspect)
table(final_panel$Region, final_panel$Credit_outlook)

# Check ESG Group
table(final_panel$ESG_Group, final_panel$Credit_outlook)

pred_probs <- predict(ordered_probit, type = "probs")
pred_probs

newdata_low <- final_panel
newdata_low$TRDI_Total <- quantile(final_panel$TRDI_Total, 0.25)

newdata_high <- final_panel
newdata_high$TRDI_Total <- quantile(final_panel$TRDI_Total, 0.75)

p_low  <- predict(ordered_probit, newdata_low, type = "probs")
p_high <- predict(ordered_probit, newdata_high, type = "probs")

colMeans(p_high - p_low)


oprobitmfx(
  formula = Credit_outlook ~ TRDI_Total + Sector_Group + Inflation +
    log(Firm_size) + GDP_Growth + ESG_Group + GHG_Intensity + Region,
  data = final_panel,
  atmean = TRUE
)


library(margins)
margins(ordered_probit)



# Panel Analysis -- #Logistic or logit 



# Second Robustness Check (without interactions first for stability)

# Binary outcome: 1 = Outlook Change (Negative or Positive), 0 = Stable
final_panel$Outlook_Change <- ifelse(final_panel$Credit_outlook == 0, 0, 1)

# Check distribution
table(final_panel$Outlook_Change)
prop.table(table(final_panel$Outlook_Change))

Probit_model <- glm(
  Outlook_Change ~ TRDI_Total + Inflation + Firm_size_Log  
  + GDP_Growth + ESG_Group + GHG_Intensity + Region,
  data = final_panel,
  family = binomial(link = "probit")
)
summary(Probit_model)
exp(coef(Probit_model))
margins(Probit_model)



logit_model <- glm(
  Outlook_Change ~ TRDI_Total + Inflation + Firm_size_Log  
  + GDP_Growth + ESG_Group + GHG_Intensity + Region,
  data = final_panel,
  family = binomial(link = "logit")
)
summary(logit_model)


exp(coef(logit_model))

margins(logit_model)

table(final_panel$ESG_Group, final_panel$Outlook_Change)

plot(ggpredict(Probit_model, terms = c("TRDI_Total[all]", "ESG_Group")))

plot(ggpredict(logit_model, terms = c("TRDI_Total[all]", "ESG_Group")))





library(ggplot2)
plot_data <- ggpredict(Probit_model, terms = c("TRDI_Total[all]", "ESG_Group"))

plot(plot_data) +
  labs(
    title = "Predicted Probability of Credit Outlook",
    x = "Sustainability Disclosure (TRDI)",
    y = "Probability"
  )


logit_change <- glm(
  Outlook_Change ~ TRDI_Total  + Inflation + Firm_size_Log + Region,
  data = final_panel,
  family = binomial(link = "logit")
)
summary(logit_change)


probit_change <- glm(
  Outlook_Change ~ TRDI_Total + Inflation + log(Firm_size)  + Region,
  data = final_panel,
  family = binomial(link = "probit")
)


summary(probit_change)




# Binary outcome: 1 = Negative outlook, 0 = Stable or Positive
final_panel$Negative_Outlook <- ifelse(final_panel$Credit_outlook == -1, 1, 0)

# Check distribution
table(final_panel$Negative_Outlook)
prop.table(table(final_panel$Negative_Outlook))


logit_model <- glm(
  Negative_Outlook ~ TRDI_Total + Inflation + Firm_size_Log  
  + GDP_Growth + ESG_Group + GHG_Intensity + Region,
  data = final_panel,
  family = binomial(link = "probit")
)
summary(logit_model)


exp(coef(logit_model))

margins(logit_model)
plot(ggpredict(logit_model, terms = c("TRDI_Total[all]", "ESG_Group")))

table(final_panel$ESG_Group, final_panel$Negative_Outlook)


# Binary outcome: 1 = Positive outlook, 0 = Negative or Stable
final_panel$Positive_Outlook <- ifelse(final_panel$Credit_outlook == 1, 1, 0)

# Check distribution
table(final_panel$Positive_Outlook)
prop.table(table(final_panel$Positive_Outlook))

logit_model <- glm(
  Positive_Outlook ~ TRDI_Total + Inflation + Firm_size_Log  
  + GDP_Growth + ESG_Group + GHG_Intensity + Region,
  data = final_panel,
  family = binomial(link = "logit")
)
summary(logit_model)


exp(coef(logit_model))

margins(logit_model)
plot(ggpredict(logit_model, terms = c("TRDI_Total[all]", "ESG_Group")))

table(final_panel$ESG_Group, final_panel$Outlook_Change)



me_results <- ocME(logit_model)
print(me_results)

step_model <- stepAIC(
  full_model,
  direction = "both",  # forward, backward, both
  trace = TRUE
)
summary(step_model)








# Binary Logit 
final_panel$Credit_outlook <- factor(
  final_panel$Credit_outlook,
  levels = c(-1, 0, 1),
  labels = c("Negative", "Stable", "Positive"),
  ordered = TRUE
)


final_panel$Outlook_change <- ifelse(
  final_panel$Credit_outlook == "Stable", 0, 1
)

prop.table(table(final_panel$Outlook_change))

#final_panel$TRDI_z <- scale(final_panel$TRDI_Total)


library(sandwich)
library(lmtest)

coeftest(
  logit_change,
  vcov = vcovHC(logit_change, type = "HC3")
)

margins(
  logit_change,
  vcov = vcovHC(logit_change, type = "HC3")
)


# Random Model pglm
library(pglm)
Random_model <- pglm(Outlook_change ~ TRDI_Total + Inflation + Region ,
                     data = final_panel,
                    family = binomial(link = "logit"), 
                    model = "random")

summary(Random_model)

step_model <- stepAIC(
  Random_model,
  direction = "both",  # forward, backward, both
  trace = TRUE
)
summary(step_model)

library(nlme)

gls_lpm <- gls(
  Outlook_change ~ TRDI_Total +  Inflation  + Region,
  data = final_panel,  method = "REML"
)

summary(gls_lpm)

gls_change_het <- gls(
  Outlook_change ~ TRDI_Total +  Inflation,
  data = final_panel,
  weights = varPower(),
  method = "REML"
)

summary(gls_change_het)


pvar(final_panel[, c(
  "TRDI_Total", "Firm_size", "GHG_Intensity"
)])





# FIXED EFFECTS MODEL
fe_model <- plm(Outlook_change ~ TRDI_Total + Inflation + Region,
                data = final_panel, 
                family = binomial(link = "logit"), 
                model = "within")

summary(fe_model)


phtest(fe_model, Random_model)


coeftest(
  fe_model,
  vcov = vcovHC(fe_model, type = "HC1", cluster = "group")
)



# LM 
simple_model <- lm(Outlook_change ~ TRDI_Total  + Inflation + Region ,
                   data = final_panel, family= "binomial")

summary(simple_model)

library(car)
vif(simple_model)



# MOdel Selection
library(MASS)





# Ordered Regression
final_panel$Credit_outlook <- factor(
  final_panel$Credit_outlook,
  ordered = TRUE,
  levels = c(-1, 0, 1)
)




ordered_probit <- polr(
  Credit_outlook ~ TRDI_Total*Sector_Group + log(Firm_size)+ ESG_Group, 
  data = final_panel,
  method = "probit",
  Hess = TRUE
)

summary(ordered_probit)


probit_top <- polr(
  Credit_outlook ~ TRDI_Total + log(Firm_size) +
    GDP_Growth + Inflation + Sector_Group,
  data = filter(Sample_final_panel, ESG_Group == "Top"),
  Hess = TRUE,
  method = "probit"
)

summary(probit_top)

pillar_probit <- polr(
  Credit_outlook ~
    TRDI_Governance +
    TRDI_Strategy +
    TRDI_RiskManagement +
    TRDI_MetricsTargets +
    log(Firm_size) + Sector_Group +
    GDP_Growth + Inflation  + Region,
  data = Sample_final_panel,
  Hess = TRUE,
  method = "probit"
)

summary(pillar_probit)

final_panel$Credit_outlook <- factor(
  final_panel$Credit_outlook,
  levels = c(-1, 0, 1),
  labels = c("Negative", "Stable", "Positive"),
  ordered = TRUE
)


logit_model <- polr(
  Credit_outlook ~ TRDI_Total + log(Firm_size) +
    GDP_Growth + Inflation + Sector_Group,
  data = final_panel,
  Hess = TRUE,
  method = "logistic"
)

summary(logit_model)

final_panel$Positive_Outlook <- ifelse(final_panel$Credit_outlook == 1, 1, 0)

binary_logit <- glm(
  Positive_Outlook ~ TRDI_Total + log(Firm_size) +
    GDP_Growth + Inflation + GHG_Intensity,
  data = final_panel,
  family = binomial(link = "logit")
)

summary(binary_logit)


str(final_panel$Credit_outlook)

interaction_probit <- polr(
  Credit_outlook ~ TRDI_Total * Sector_Group +
    log(Firm_size)  +
    GDP_Growth + Inflation + GHG_Intensity,
  data = final_panel,
  Hess = TRUE,
  method = "probit"
)

summary(interaction_probit)





vars_cont <- final_panel[, c(
  "TRDI_Total",
  "Firm_size",
  "GDP_Growth",
  "Inflation"
)]

cor(vars_cont, use = "pairwise.complete.obs")

cor(vars_cont, method = "spearman", use = "pairwise.complete.obs")


cor.test(
  final_panel$TRDI_Total,
  as.numeric(final_panel$Credit_outlook),
  method = "spearman"
)

lpm_proxy <- lm(
  Outlook_change ~ TRDI_Total_Log  +
    log(Firm_size) + Inflation+ Region,
  data = final_panel
)

summary(lpm_proxy)

vif(lpm_proxy)

final_panel$Negative_change <- ifelse(
  final_panel$Credit_outlook == "Negative", 1, 0
)

library(ggeffects)
plot(ggpredict(logit_change, terms = c("TRDI_Total", "ESG_Group")))

Sample_final_panel$Credit_outlook <-
  as.numeric(as.character(Sample_final_panel$Credit_outlook))

Sample_final_panel$Credit_outlook <-
  as.numeric(as.character(Sample_final_panel$Credit_outlook))

Sample_final_panel$Company <- as.factor(Sample_final_panel$Company)





library(moments)
# Descriptive statistics by sector
descriptive_table <- final_panel %>%
  group_by(Sector_Group) %>%
  summarise(
    n_TRDI = sum(!is.na(TRDI_Total)),
    mean_TRDI = mean(TRDI_Total, na.rm = TRUE),
    median_TRDI = median(TRDI_Total, na.rm = TRUE),
    sd_TRDI = sd(TRDI_Total, na.rm = TRUE),
    min_TRDI = min(TRDI_Total, na.rm = TRUE),
    max_TRDI = max(TRDI_Total, na.rm = TRUE),
    skew_TRDI = skewness(TRDI_Total, na.rm = TRUE),
    shapiro_TRDI_p = if(n_TRDI >= 3 & n_TRDI <= 5000) shapiro.test(TRDI_Total)$p.value else NA,
    
    n_Credit = sum(!is.na(Credit_outlook)),
    mean_Credit = mean(Credit_outlook, na.rm = TRUE),
    median_Credit = median(Credit_outlook, na.rm = TRUE),
    sd_Credit = sd(Credit_outlook, na.rm = TRUE),
    min_Credit = min(Credit_outlook, na.rm = TRUE),
    max_Credit = max(Credit_outlook, na.rm = TRUE),
    skew_Credit = skewness(Credit_outlook, na.rm = TRUE),
    shapiro_Credit_p = if(n_Credit >= 3 & n_Credit <= 5000) shapiro.test(Credit_outlook)$p.value else NA
  )

descriptive_table


library(stargazer)

stargazer(
  ordered_model,
  type = "latex",
  title = "Ordered Logistic Regression Results: Credit Outlook",
  dep.var.labels = "Credit Outlook",
  covariate.labels = c(
    "TRDI (log)",
    "Sector: Financial Services",
    "Sector: Industrial",
    "Sector: Other",
    "Inflation",
    "Firm Size (log)",
    "ESG Group: Average",
    "ESG Group: Top",
    "GDP Growth",
    "GHG Intensity",
    "Region: Finland",
    "Region: France",
    "Region: Germany",
    "Region: Ireland",
    "Region: Italy",
    "Region: Netherlands",
    "Region: Poland",
    "Region: Sweden",
    "Region: Switzerland"
  ),
  omit.stat = c("LL", "aic"),
  star.cutoffs = c(0.1, 0.05, 0.01)
)

              