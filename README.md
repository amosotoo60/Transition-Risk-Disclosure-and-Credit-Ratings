# Transition-Risk Disclosure and Credit Ratings: A Comparative Study Across ESG Performance

MSc thesis in Data Analytics for Business and Society, Ca' Foscari University of Venice. The thesis was approved in February 2026.

**Author:** Amos Otoo

📄 [Read the full thesis (PDF)](thesis/Transition_Risk_Disclosure_and_Credit_Ratings_Thesis.pdf)

## Research question

When a firm discloses its climate transition risk in more detail, does it get more favourable credit rating outlooks? And does that effect differ between firms with strong and weak ESG ratings?

## Approach

1. **Text mining corporate sustainability reports.** The pipeline extracts text from the sustainability and integrated reports of 15 Euro Stoxx 600 firms for 2019–2023 (75 firm-year reports). It uses `pdftools`, `quanteda` and `stringr` in R.
2. **Transition Risk Disclosure Index (TRDI).** A 60-indicator keyword and regex checklist built from the IFRS S2 / ESRS E1 interoperability guidance and the TCFD pillars:
   - Governance (10 indicators)
   - Strategy (20)
   - Risk Management (10)
   - Metrics & Targets (20)

   Each report gets a score for each pillar and a total score.
3. **Credit outlooks.** The dependent variable is the credit rating outlook from Fitch, Moody's and S&P (negative / stable / positive).
4. **Econometrics.** An ordered logit is the main model, with average marginal effects and predicted probabilities. It controls for firm size, GDP growth, inflation, GHG intensity, ESG rating group and region. Robustness checks cover TRDI in levels, ordered probit, binary logit and probit, and a Brant test.

![Conceptual framework](figures/conceptual_framework.png)

## Key findings

- More detailed transition-risk disclosure goes with **significantly more favourable credit outlooks**. The coefficient on log TRDI is 7.96 (p < 0.05).
- **Average marginal effects:** a one-unit increase in log TRDI lowers the probability of a negative outlook by about **43.7 percentage points**. It raises the probability of a positive outlook by about **34.9 percentage points**.
- The effect is **strongest for low-ESG firms**. This is consistent with signalling theory: extra transparency tells rating agencies the most about firms with weaker ESG reputations. For top-ESG firms, disclosure acts more like a baseline expectation.

![Predicted probabilities](figures/predicted_probabilities.png)

| TRDI by credit outlook | TRDI vs. credit outlook |
|---|---|
| ![Boxplot](figures/boxplot_trdi_by_outlook.png) | ![Scatter](figures/scatter_trdi_vs_outlook.png) |

## Repository structure

```
├── thesis/                     Full thesis (PDF)
├── code/
│   ├── 01_text_mining_trdi.R   PDF text extraction, 60-indicator TRDI scoring, firm-year panel
│   └── 02_regression_analysis.R Descriptives, correlations, ordered logit/probit, marginal effects, robustness
├── data/
│   └── trdi_panel_df.csv/.xlsx TRDI scores (4 pillars + total) for 15 firms, 2019–2023
└── figures/                    Framework diagram and result plots
```

## Data availability

- **Included:** the TRDI panel produced by the text-mining pipeline, built from the companies' public sustainability reports.
- **Not included:** the sustainability report PDFs, and the credit rating and ESG data. Download the reports from each company's website and place them in `data/sustainability_reports/<Company>/`. The credit rating outlooks and ESG data came from Bloomberg and are licensed, so they can't be shared. To run `02_regression_analysis.R`, put your own copy in `data/credit_rating_esg_data.xlsx`.

## Tools

R (`pdftools`, `quanteda`, `stm`, `tidytext`, `MASS::polr`, `ggeffects`, `sandwich`, `lmtest`; optionally `erer`, `margins`, `brant`, `stargazer`) and Bloomberg Terminal.

## Reproducing the analysis

1. Open `Sustainability_Disclosure_Codes.Rproj`, so that paths are relative to the repository root.
2. Run `code/01_text_mining_trdi.R`. It rebuilds `data/trdi_panel_df.xlsx` from the report PDFs. You can skip this step, because the output is already included.
3. Run `code/02_regression_analysis.R`. It needs `data/credit_rating_esg_data.xlsx`. The script runs from start to finish in this order:
   - descriptives
   - Spearman correlations
   - baseline ordered logit
   - marginal effects
   - predicted probabilities
   - robustness checks: TRDI in levels, ordered probit, binary logit and probit with HC3 errors, pillar-level and sector-interaction models

   It saves figures to `figures/` and tables to `output/`. The steps that use optional packages are skipped if those packages aren't installed.

## Contact

[LinkedIn](https://www.linkedin.com/in/amos-otoo-317ba2191/) · [Portfolio](https://amosotoo60.github.io/portfolio/) · [GitHub](https://github.com/amosotoo60)
