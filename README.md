# Decoding Hospital Pricing: Analyzing Negotiated Price Variation Across Bay Area Hospitals

[![Live Shiny App](https://img.shields.io/badge/Live_App-shinyapps.io-15803D?style=for-the-badge)](https://arshia-jain.shinyapps.io/bay-area-hospital-prices/)
[![Language](https://img.shields.io/badge/R-4.3+-DB2777?style=for-the-badge&logo=r&logoColor=white)](https://www.r-project.org/)

An end-to-end R data engineering pipeline and interactive R Shiny decision tool that audits federal CMS v3.0 Hospital Price Transparency Machine-Readable Files across **13 San Francisco Bay Area acute-care hospitals** and **8 standardized outpatient procedures**.

---

## Project Overview

Under federal hospital price transparency rules (45 CFR § 180.50), U.S. hospitals must publish machine-readable files containing discounted self-pay cash rates and insurer-negotiated rates. In practice, these files span hundreds of megabytes of inconsistent CSV and nested JSON schemas that patients cannot easily compare.

This project converts raw compliance disclosures into an interactive consumer and policy tool that:
1. **Ranks lowest-cost hospitals** by out-of-pocket estimate within a user-specified Bay Area ZIP-code driving radius.
2. **Detects Cash-vs.-Insurance Arbitrage**, automatically flagging when a hospital's self-pay cash rate undercuts an insured patient's high-deductible out-of-pocket bill.
3. **Quantifies Pricing Consistency** via our original **Insurance-Adjusted Price Disparity Score (IAPDS, 0–100)**.
4. **Tests Price-Quality Alignment** against official CMS Care Compare hospital quality star ratings.

---

## Key Empirical Findings

* **Extreme Price Dispersion:** Published self-pay cash prices vary **8.5x to 14.4x** across Bay Area hospitals for identical outpatient procedures (e.g., Brain MRI CPT `70551` ranges from **$1,076** at UCSF Medical Center to **$15,492** at San Ramon Regional Medical Center). Median in-network negotiated insurance rates span **10.3x to 75.7x**.
* **Near-Zero Quality Correlation ($r \approx 0$):** Correlation between hospital cash price and CMS Care Compare star ratings is statistically indistinguishable from zero ($r = -0.12$ to $+0.01$, $p > 0.73$). Five-star UCSF Medical Center posts the lowest cash rates across core imaging and lab tests—up to 14x lower than lower-rated facilities.
* **System-Driven Pricing:** Multi-campus health systems price uniformly across branches (all 3 Sutter Health campuses quote **$5,481** cash for a Brain MRI), indicating corporate contracting power rather than clinical complexity drives regional price gaps.

---

## Original Methodology: Insurance-Adjusted Price Disparity Score (IAPDS)

To measure how inconsistently each hospital prices identical care across insurers, we developed the **IAPDS (0–100 scale)** for each hospital-procedure pair:

$$\text{IAPDS} = 0.45 \times \text{Norm}(\text{CV}_{\text{within}}) + 0.35 \times \text{Norm}\left(\frac{\text{Median}_{\text{hosp}}}{\text{Median}_{\text{BayArea}}}\right) + 0.20 \times \text{QualityPenalty}_{\text{CMS}}$$

* **Within-Hospital Insurer Dispersion (45%):** Coefficient of variation ($\text{CV} = \sigma / \mu$) across all negotiated insurance plans quoted at that facility.
* **Cross-Hospital Relative Markup (35%):** Ratio of the hospital's median negotiated rate to the regional Bay Area median for that CPT code.
* **CMS Quality Alignment Penalty (20%):** Scales inversely with CMS Care Compare overall star ratings (1–5 stars).

---

## Scope: Hospitals & Standardized CPT Codes

### Audited Hospitals (13 Facilities, 9 Health Systems)
* **Academic & Public Safety-Net:** UCSF Medical Center (Parnassus), UCSF Benioff Children's Hospital Oakland, Stanford Health Care, Alameda Health System (Highland Hospital)
* **Sutter Health:** Alta Bates Summit Medical Center (Oakland), Eden Medical Center (Castro Valley), California Pacific Medical Center (Van Ness, SF)
* **John Muir Health:** Concord Medical Center, Walnut Creek Medical Center
* **Tenet / Dignity / Kaiser / Independent:** San Ramon Regional Medical Center, St. Francis Memorial Hospital (SF), St. Mary's Medical Center (SF), Kaiser Permanente San Francisco Medical Center

### Standardized Outpatient CPT Codes (8 Procedures)
| Category | CPT Code | Procedure Description |
| :--- | :--- | :--- |
| **Imaging** | `70551` | MRI Brain without Contrast |
| **Imaging** | `73721` | MRI Lower Extremity Joint (Knee) without Contrast |
| **Imaging** | `71046` | Chest X-Ray (2 Views) |
| **Endoscopy** | `45378` | Diagnostic Colonoscopy |
| **Laboratory** | `85025` | Complete Blood Count (CBC) with Differential |
| **Laboratory** | `80053` | Comprehensive Metabolic Panel (CMP) |
| **Laboratory** | `80048` | Basic Metabolic Panel (BMP) |
| **Laboratory** | `80061` | Lipid Panel |

---

## Repository Structure & Pipeline

```text
├── app.R                          # Interactive R Shiny web application (6 navigation tabs)
├── bay_area_prices.Rproj          # RStudio project file
├── scripts/
│   ├── 01_inspect.R               # Lightweight schema & size auditor for CMS CSV/JSON files
│   ├── 02_clean.R                 # Multi-schema parser & CPT filter (removes modifier-26 & $1 placeholders)
│   ├── 03_standardize.R           # Carrier harmonization, percentage-contract mapping & CMS star merge
│   ├── 04_analyze.R               # Computes IAPDS (0–100), dispersion ratios & Pearson correlations
│   └── 05_charts.R                # Exports 300-DPI publication figures for tri-fold showcase board
├── data_clean/
│   ├── shiny_enriched_prices.rds  # Cleaned, standardized hospital & payer rate table
│   └── shiny_iapds_metrics.rds    # Precomputed hospital-level IAPDS and dispersion metrics
└── figures/
    ├── board_figure_1_cash_spread.png
    ├── board_figure_2_price_vs_quality.png
    ├── board_figure_3_iapds.png
    └── board_qr_code.png