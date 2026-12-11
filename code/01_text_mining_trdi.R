# Text mining to Analysis
# 1. TM
# 2. Qunateda
# 3. tidytext
# 4. Text clean
# 5. stm
# 6. topicmodel 

# -------------------------------------------------------------------------
# 1. SETUP & LIBRARIES
# -------------------------------------------------------------------------
library(pdftools)
library(quanteda)
library(dplyr)
library(stringr)
library(tidyr)
library(stm)
library(tidytext)
library(ggplot2)
library(quanteda.textstats)


# -------------------------------------------------------------------------
# TRANSITION RISK DISCLOSURE INDEX (TRDI) CHECKLIST
# -------------------------------------------------------------------------
# Based on IFRS S2, ESRS E1, and TCFD pillars.
# Keywords use Regex for flexible matching.

trdi_checklist <- list(
  
  # =========================================================================
  # PILLAR 1: GOVERNANCE (10 Indicators)
  # =========================================================================
  GOV1_Board_Oversight    = c("board oversight", "board responsibility", "climate responsibility", "governance body"),
  GOV2_Board_Mandate      = c("terms of reference", "board mandate", "charter", "committee charter", "governance charter"),
  GOV3_Competence         = c("climate expertise", "sustainability expertise", "competence", "skills matrix", "climate literacy"),
  GOV4_Remuneration       = c("remuneration", "executive compensation", "incentive", "bonus", "variable pay", "linked to climate", "linked to ghg"),
  GOV5_Strategy_Informed  = c("strategy informed by", "board discussion", "strategic oversight", "inform strategy"),
  GOV6_Reporting_Freq     = c("frequency of reporting", "agenda item", "quarterly review", "board meeting frequency"),
  GOV7_Delegation         = c("delegated authority", "management role", "management responsibility", "executive committee", "cso"),
  GOV8_CapEx_Oversight    = c("capex oversight", "capital allocation", "investment committee", "oversight of capital"),
  GOV9_Due_Diligence      = c("due diligence process", "oversight of due diligence", "environmental due diligence"),
  GOV10_Internal_Controls = c("internal control", "control environment", "monitoring procedure", "internal audit"),
  
  # =========================================================================
  # PILLAR 2: STRATEGY (20 Indicators)
  # =========================================================================
  STR1_Risks_Time_Horizon = c("short.*medium.*long", "time horizons", "risk horizon"),
  STR2_Planning_Horizon   = c("strategic planning", "planning horizon", "years"),
  STR3_Transition_Plan    = c("transition plan", "1.5°c", "1.5 degree", "paris agreement alignment", "net zero strategy"),
  STR4_Scenario_Analysis  = c("scenario analysis", "climate scenario", "iea", "ngfs", "ipcc"),
  STR5_1.5C_Scenario      = c("1.5°c scenario", "net zero scenario", "below 2°c"),
  STR6_Fin_Effects_Asset  = c("financial effect.*asset", "asset impairment", "write-off", "stranded asset", "financial position"),
  STR7_Fin_Effects_Perf   = c("financial effect.*revenue", "financial performance", "revenue impact", "cost impact", "operating cost"),
  STR8_Anticipated_Eff    = c("anticipated financial", "future financial effect", "projected impact"),
  STR9_Decarb_Levers      = c("decarbonization lever", "electrification", "efficiency measures", "fuel switch", "ccus"),
  STR10_Locked_In_Emiss   = c("locked-in", "committed emissions", "asset life"),
  STR11_Fin_Planning      = c("financial planning", "budget allocation", "financial resource"),
  STR12_Resilience        = c("resilience of strategy", "strategic resilience", "business model resilience"),
  STR13_Biz_Model_Adapt   = c("business model", "value creation", "adaptation of strategy"),
  STR14_Opportunities     = c("climate opportunity", "climate-related opportunity", "market opportunity"),
  STR15_Key_Assumptions   = c("key assumption", "carbon price assumption", "critical assumption", "estimation uncertainty"),
  STR16_Funding_Sources   = c("funding source", "green bond", "sustainable finance", "capital availability"),
  STR17_Gross_Risk        = c("gross risk", "financial implication", "unmitigated risk"),
  STR18_Supply_Chain      = c("supply chain strategy", "procurement strategy", "upstream strategy"),
  STR19_Resource_Avail    = c("resource availability", "human capital", "skilled personnel", "capacity building"),
  STR20_Lobbying          = c("lobbying", "political engagement", "trade association", "advocacy"),
  
  # =========================================================================
  # PILLAR 3: RISK MANAGEMENT (10 Indicators)
  # =========================================================================
  RM1_ID_Process          = c("identification process", "risk assessment process", "identify climate risk"),
  RM2_ERM_Integration     = c("enterprise risk management", "erm", "integrated risk", "risk framework"),
  RM3_Prioritization      = c("prioritization", "materiality assessment", "significance of risk", "relative significance"),
  RM4_Internal_Carbon_P   = c("internal carbon price", "shadow price", "carbon fee"),
  RM5_ICP_Price_Level     = c("price per ton", "eur/t", "usd/t", "carbon price level"),
  RM6_Risk_Mgmt_Process   = c("monitor risk", "manage risk", "mitigation action", "risk response"),
  RM7_Double_Materiality  = c("double materiality", "impact materiality", "financial materiality"),
  RM8_Policy_Legal_Risk   = c("policy risk", "legal risk", "regulation", "litigation", "carbon tax"),
  RM9_Tech_Market_Risk    = c("market risk", "technology risk", "substitution", "changing consumer"),
  RM10_Process_Changes    = c("process change", "reporting period change", "evolution of risk"),
  
  # =========================================================================
  # PILLAR 4: METRICS & TARGETS (20 Indicators)
  # =========================================================================
  MT1_Scope1_2            = c("scope 1", "scope 2", "direct emissions", "gross scope"),
  MT2_Scope3              = c("scope 3", "value chain emissions", "indirect emissions"),
  MT3_Intensity           = c("emission intensity", "ghg intensity", "carbon intensity", "per unit of revenue"),
  MT4_Absolute_Targets    = c("reduction target", "absolute target", "ghg target"),
  MT5_SBTi                = c("sbti", "science based target", "science-based"),
  MT6_Taxonomy_Turnover   = c("taxonomy-aligned turnover", "green revenue", "eligible turnover", "taxonomy alignment"),
  MT7_Taxonomy_CapEx      = c("taxonomy-aligned capex", "green capex", "aligned capital expenditure"),
  MT8_Taxonomy_OpEx       = c("taxonomy-aligned opex", "green opex", "aligned operating expenditure"),
  MT9_Transition_CapEx    = c("transition capex", "climate capex", "dedicated capex"),
  MT10_Vulnerable_Assets  = c("assets vulnerable", "physical risk exposure", "transition risk exposure"),
  MT11_Aligned_Assets     = c("assets aligned", "opportunity exposure"),
  MT12_Renewable_Energy   = c("renewable energy", "renewable electricity", "energy mix", "renewable share"),
  MT13_Interim_Targets    = c("interim target", "2030 target", "near-term target", "milestone"),
  MT14_Carbon_Credits     = c("carbon credit", "offset", "compensation", "removal"),
  MT15_Fossil_Fuel_Exp    = c("fossil fuel sector", "fossil fuel activity", "coal", "oil and gas"),
  MT16_Industry_Metrics   = c("sasb", "industry standard", "sector specific", "industry-based"),
  MT17_Base_Year          = c("base year", "baseline", "reference year"),
  MT18_Assurance          = c("external assurance", "limited assurance", "reasonable assurance", "audit opinion"),
  MT19_Methodology        = c("ghg protocol", "methodology", "iso 14064", "calculation method"),
  MT20_Progress_Tracking  = c("progress towards target", "performance against target", "on track")
)

# Total Indicators Check
print(paste("Total Indicators Defined:", length(trdi_checklist)))


pillar_map <- data.frame(
  Indicator = names(trdi_checklist),
  Pillar = c(
    rep("Governance", 10),
    rep("Strategy", 20),
    rep("Risk_Management", 10),
    rep("Metrics_Targets", 20)
  ),
  stringsAsFactors = FALSE
)



#TRDI SCORING FUNCTION

calculate_trdi_score <- function(text, checklist) {
  text_clean <- tolower(text)
  text_clean <- gsub("\\s+", " ", text_clean)
  
  scores <- numeric(length(checklist))
  names(scores) <- names(checklist)
  
  for (i in seq_along(checklist)) {
    keywords <- checklist[[i]]
    keywords_safe <- stringr::str_replace_all(keywords, "\\.", "\\\\.")
    pattern <- paste0("\\b(", paste(keywords_safe, collapse = "|"), ")\\b")
    scores[i] <- as.integer(stringr::str_detect(text_clean, pattern))
  }
  return(scores)
}



calculate_pillar_trdi <- function(scores_vector, pillar_map) {
  
  scores_df <- data.frame(
    Indicator = names(scores_vector),
    Score = as.numeric(scores_vector),
    stringsAsFactors = FALSE
  )
  
  scores_df <- merge(scores_df, pillar_map, by = "Indicator")
  
  pillar_scores <- scores_df %>%
    dplyr::group_by(Pillar) %>%
    dplyr::summarise(
      Pillar_TRDI = sum(Score) / dplyr::n(),
      .groups = "drop"
    )
  
  total_trdi <- sum(scores_df$Score) / nrow(scores_df)
  
  list(
    Governance_TRDI      = pillar_scores$Pillar_TRDI[pillar_scores$Pillar == "Governance"],
    Strategy_TRDI        = pillar_scores$Pillar_TRDI[pillar_scores$Pillar == "Strategy"],
    RiskMgmt_TRDI        = pillar_scores$Pillar_TRDI[pillar_scores$Pillar == "Risk_Management"],
    MetricsTargets_TRDI  = pillar_scores$Pillar_TRDI[pillar_scores$Pillar == "Metrics_Targets"],
    Total_TRDI           = total_trdi
  )
}

# Root folder containing all company folders
root_folder <- "data/sustainability_reports"

# Identify company folders
company_folders <- list.dirs(root_folder, recursive = FALSE)

# Initialize final TRDI panel dataset
trdi_panel_df <- data.frame()

for (company_path in company_folders) {
  
  company_name <- basename(company_path)
  cat("\nProcessing company:", company_name, "\n")
  
  pdf_files <- list.files(company_path, pattern = "\\.pdf$", full.names = TRUE)
  
  if (length(pdf_files) == 0) {
    warning(paste("No PDF files found for", company_name))
    next
  }
  
  for (file_path in pdf_files) {
    
    filename <- basename(file_path)
    report_year <- stringr::str_extract(filename, "20[1-2][0-9]")
    
    if (is.na(report_year)) next
    
    cat("  →", company_name, "-", report_year, "\n")
    
    # Extract PDF text
    text_pages <- pdftools::pdf_text(file_path)
    text_full <- paste(text_pages, collapse = " ")
    
    # Indicator-level TRDI scoring
    scores <- calculate_trdi_score(text_full, trdi_checklist)
    
    # Pillar-level aggregation
    trdi_results <- calculate_pillar_trdi(scores, pillar_map)
    
    # Build panel row
    panel_row <- data.frame(
      Company = company_name,
      Year = as.integer(report_year),
      
      TRDI_Governance = trdi_results$Governance_TRDI,
      TRDI_Strategy = trdi_results$Strategy_TRDI,
      TRDI_RiskManagement = trdi_results$RiskMgmt_TRDI,
      TRDI_MetricsTargets = trdi_results$MetricsTargets_TRDI,
      
      TRDI_Total = trdi_results$Total_TRDI
    )
    
    trdi_panel_df <- dplyr::bind_rows(trdi_panel_df, panel_row)
  }
}


# Standardise company names (local folder was named "Iberbrola")
trdi_panel_df$Company <- dplyr::recode(trdi_panel_df$Company, "Iberbrola" = "Iberdrola")

library(writexl)
write_xlsx(trdi_panel_df, "data/trdi_panel_df.xlsx")






