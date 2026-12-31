# Child Decision Autonomy — Dyadic R Analysis

Quantitative analysis pipeline for the B.Sc. Psychology thesis (*Entscheidungsautonomie aus Sicht des Kindes*, FernUniversität in Hagen, submitted June 2026). Repository focuses strictly on reproducible statistical modeling rather than the full theoretical manuscript.

## Overview
Evaluates predictors of behavioral decision autonomy (APDI) in parent-child dyads ($N = 52$, children aged 6–14) across social domains (personal vs. prudential), birth order, parenting styles (APQ), and parental risk propensity.

## Key Models & Checks
* **Diagnostics:** Multicollinearity checks (VIF) and bivariate correlation matrices.
* **H1 (Domain × Age):** Linear mixed-effects model (`lmerTest`) with participant random intercepts.
* **H2 & H4 (Family Context):** Linear regression models testing birth-order trajectories and risk-score moderation.
* **H3 (Mediation):** Bootstrapped mediation (`mediation` package) for birth order → discipline → autonomy.
* **H5 (Gender):** Type-III ANCOVA on prudential autonomy controlling for age.
* **H6 (Dyadic Gap):** Paired $t$-tests and RMSD discrepancies between child and parent reports.

## Repository Structure
* `autonomy_analysis.R` — Data preparation, reliability/VIF checks, hypothesis tests, and correlation plot export.
* `data/` — *Excluded by default.* Place an authorized copy of `Parents_children.xlsx` here if permitted by ethics/data-access terms.

## Data Privacy
Raw and processed participant spreadsheets (`Parents_children.xlsx`, `Final_Data_APDI.csv`) are **excluded** for ethical and privacy reasons. Without a local file under `data/`, `autonomy_analysis.R` falls back to synthetic placeholder data for dry-run verification.

## Usage
1. Create repository `child-decision-autonomy-r`.
2. Add `autonomy_analysis.R` and this `README.md`.
3. Run `autonomy_analysis.R` in R/RStudio (install required CRAN packages if missing).
