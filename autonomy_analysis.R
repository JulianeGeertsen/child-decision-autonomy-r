# Title: Dyadic Analysis of Decision Autonomy in Middle Childhood
# Author: Juliane Anne Geertsen
# Context: B.Sc. Psychology Thesis (FernUniversität in Hagen), cleaned for GitHub

# --- 1. Packages ---
suppressPackageStartupMessages({
  library(readxl)
  library(tidyverse)
  library(psych)
  library(car)
  library(mediation)
  library(effectsize)
  library(lme4)
  library(lmerTest)
  library(ggeffects)
  library(ggcorrplot)
})

set.seed(2026)

# --- 2. Data Loading & Exclusion Criteria ---
data_path <- file.path("data", "Parents_children.xlsx")

if (file.exists(data_path)) {
  raw_df <- readxl::read_excel(data_path)
  raw_df[raw_df == 999] <- NA
} else {
  message("data/Parents_children.xlsx not found. Running dry-run with synthetic data.")
  n <- 52
  age <- runif(n, 6, 14)
  pers_c <- pmin(pmax(0.75 + 0.06 * age + rnorm(n, 0, 0.25), 0), 2)
  prud_c <- pmin(pmax(0.35 + 0.05 * age + rnorm(n, 0, 0.30), 0), 2)
  raw_df <- tibble(
    ID = sprintf("DYAD%03d", seq_len(n)),
    C_Parents_dist = 0,
    Age_Child_C2 = age,
    Age_C_1 = age,
    Age_C_2 = NA_real_,
    Age_C_3 = NA_real_,
    Age_C_4 = NA_real_,
    Gender_child = sample(c(0, 1), n, replace = TRUE),
    Parent_edu = sample(3:10, n, replace = TRUE),
    score_personal_child = pers_c,
    score_prudential_child = prud_c,
    score_personal = pmin(pmax(pers_c - 0.07 + rnorm(n, 0, 0.18), 0), 2),
    score_prudential = pmin(pmax(prud_c + 0.08 + rnorm(n, 0, 0.22), 0), 2),
    score_Involvement = pmin(pmax(rnorm(n, 2.5, 0.6), 0), 4),
    score_Positive = pmin(pmax(rnorm(n, 3.4, 0.45), 0), 4),
    score_Discipline = pmin(pmax(rnorm(n, 1.86, 0.65), 0), 4),
    risk_score = pmin(pmax(rnorm(n, 3.85, 1.5), 0), 10)
  )
}

df <- raw_df
if (all(c("C_Parents_dist", "Age_Child_C2") %in% names(df))) {
  df <- df %>%
    filter(C_Parents_dist <= 0) %>%
    filter(!(Age_Child_C2 == 5 & !is.na(Age_Child_C2)))
}

if (!"ID" %in% names(df)) {
  df$ID <- if ("Case_ID" %in% names(df)) df$Case_ID else seq_len(nrow(df))
}

# --- 3. Item Lists & Score Computation (when raw items are present) ---
items_child <- c(
  "C_Dec_A1", "C_Dec_A2", "C_Dec_A3", "C_Dec_A4",
  "C_Dec_Fri1", "C_Dec_Fri2", "C_Dec_Fri13", "C_Dec_Fri4",
  "C_Dec_Food1", "C_Dec_Food2", "C_Dec_Food3", "C_Dec_Food4",
  "C_Dec_Med1", "C_Dec_Med2", "C_Dec_Med3", "C_Dec_Med4",
  "C_Dec_Med5", "C_Dec_Med6", "C_Dec_Med7", "C_Dec_Med8",
  "C_Dec_Le1", "C_Dec_Le2", "C_Dec_Le3",
  "C_Dec_School1", "C_Dec_School2", "C_Dec_School3",
  "C_Dec_Mon1", "C_Dec_Mon2", "C_Dec_Room1", "C_Dec_Room2",
  "C_Dec_Hea1", "C_Dec_Hea2", "C_Dec_Cur1", "C_Dec_Cur2",
  "C_Dec_Chor1", "C_Dec_Chor2"
)
items_parent <- sub("^C_", "", items_child)
pers_c <- c("C_Dec_A1", "C_Dec_A2", "C_Dec_A3", "C_Dec_A4", "C_Dec_Fri1", "C_Dec_Fri2", "C_Dec_Fri13", "C_Dec_Le1", "C_Dec_Le2", "C_Dec_Mon1", "C_Dec_Mon2", "C_Dec_Room1", "C_Dec_Room2", "C_Dec_Cur1", "C_Dec_Cur2", "C_Dec_Chor2")
prud_c <- c("C_Dec_Food1", "C_Dec_School1", "C_Dec_School2", "C_Dec_School3", "C_Dec_Chor1")
pers_p <- sub("^C_", "", pers_c)
prud_p <- sub("^C_", "", prud_c)
items_inv <- paste0("APQ_V", 1:6)
items_pos <- paste0("APQ_P", 1:6)
items_dis <- paste0("APQ_D", 1:6)

if (all(items_child %in% names(df))) {
  df$APDI_Child <- rowMeans(df[, items_child], na.rm = TRUE)
  df$score_personal_child <- rowMeans(df[, pers_c], na.rm = TRUE)
  df$score_prudential_child <- rowMeans(df[, prud_c], na.rm = TRUE)
}
if (all(items_parent %in% names(df))) {
  df$APDI_Parent <- rowMeans(df[, items_parent], na.rm = TRUE)
  df$score_personal <- rowMeans(df[, pers_p], na.rm = TRUE)
  df$score_prudential <- rowMeans(df[, prud_p], na.rm = TRUE)
}
if (all(items_inv %in% names(df))) df$score_Involvement <- rowMeans(df[, items_inv], na.rm = TRUE)
if (all(items_pos %in% names(df))) df$score_Positive <- rowMeans(df[, items_pos], na.rm = TRUE)
if (all(items_dis %in% names(df))) df$score_Discipline <- rowMeans(df[, items_dis], na.rm = TRUE)

risk_cols <- intersect(names(df), c("Risk_gen", "Risk_car", "Risk_mon", "Risk_leis", "Risk_job", "Risk_hea", "Risk_hum"))
if (!"risk_score" %in% names(df) && length(risk_cols) > 0) {
  df$risk_score <- rowMeans(df[, risk_cols], na.rm = TRUE)
}

# Fixed BirthOrder calculation (numeric sibling ages, not string literals)
age_cols <- intersect(names(df), c("Age_C_1", "Age_C_2", "Age_C_3", "Age_C_4"))
if (!"BirthOrder" %in% names(df) && length(age_cols) > 0) {
  df$BirthOrder <- apply(df[, c("Age_Child_C2", age_cols)], 1, function(row_vals) {
    vals <- suppressWarnings(as.numeric(row_vals))
    target_age <- vals[1]
    sib_ages <- vals[-1]
    sum(sib_ages >= target_age, na.rm = TRUE)
  })
} else if (!"BirthOrder" %in% names(df)) {
  df$BirthOrder <- sample(0:2, nrow(df), replace = TRUE)
}

df <- df %>%
  mutate(
    Birth_Order_2Groups = fct_collapse(
      as.factor(BirthOrder),
      "First/Only" = intersect(levels(as.factor(BirthOrder)), c("0", "1")),
      "Later-born" = intersect(levels(as.factor(BirthOrder)), c("2", "3", "4"))
    ),
    Gender_child_factor = factor(Gender_child, levels = c(0, 1), labels = c("Girls", "Boys")),
    Age_centered = as.numeric(scale(Age_Child_C2, scale = FALSE)),
    Risk_centered = as.numeric(scale(risk_score, scale = FALSE))
  )

# --- 4. Diagnostics & Correlations ---
vif_model <- lm(
  score_personal_child ~ Age_centered + Risk_centered + score_Positive + score_Involvement + score_Discipline,
  data = df
)
print(car::vif(vif_model))

corr_df <- df %>%
  dplyr::select(BirthOrder, score_Discipline, score_personal_child, Age_Child_C2, risk_score) %>%
  dplyr::rename(
    "Birth Order" = BirthOrder,
    "Discipline" = score_Discipline,
    "Personal Autonomy" = score_personal_child,
    "Child Age" = Age_Child_C2,
    "Risk Score" = risk_score
  )
corr_mat <- cor(corr_df, use = "complete.obs")
print(round(corr_mat, 2))

# --- 5. Hypothesis Tests ---
# H1: LMM (Age x Domain)
data_long_lmm <- df %>%
  pivot_longer(
    cols = c(score_personal_child, score_prudential_child),
    names_to = "Domain",
    values_to = "APDI_Score"
  ) %>%
  mutate(Domain = factor(if_else(Domain == "score_personal_child", "Personal", "Prudential")))

model_lmm <- lmerTest::lmer(APDI_Score ~ Age_centered * Domain + (1 | ID), data = data_long_lmm)
print(summary(model_lmm))

# H2: Birth order trajectories
mod_H2 <- lm(score_personal_child ~ Age_Child_C2 * Birth_Order_2Groups, data = df)
print(summary(mod_H2))

# H3: Mediation (BirthOrder -> Discipline -> Personal Autonomy)
med_df <- df %>% dplyr::select(BirthOrder, score_Discipline, score_personal_child) %>% drop_na()
if (nrow(med_df) > 10) {
  model_m <- lm(score_Discipline ~ BirthOrder, data = med_df)
  model_y <- lm(score_personal_child ~ BirthOrder + score_Discipline, data = med_df)
  med_res <- mediation::mediate(model_m, model_y, treat = "BirthOrder", mediator = "score_Discipline", boot = TRUE, sims = 1000)
  print(summary(med_res))
}

# H4: Moderation (Parental Risk Score)
mod_model <- lm(score_personal_child ~ Age_centered * Risk_centered, data = df)
print(summary(mod_model))

# H5: ANCOVA (Prudential Autonomy by Age & Gender)
final_ancova <- lm(score_prudential_child ~ Age_Child_C2 + Gender_child_factor, data = df)
print(car::Anova(final_ancova, type = "III"))

# H6: Dyadic Gap & RMSD
print(t.test(df$score_personal_child, df$score_personal, paired = TRUE))
print(t.test(df$score_prudential_child, df$score_prudential, paired = TRUE))
df$gap_personal <- df$score_personal_child - df$score_personal
df$gap_prudential <- df$score_prudential_child - df$score_prudential
cat("RMSD Personal:", sqrt(mean(df$gap_personal^2, na.rm = TRUE)), "\n")
cat("RMSD Prudential:", sqrt(mean(df$gap_prudential^2, na.rm = TRUE)), "\n")

# --- 6. Outputs ---
dir.create("outputs", showWarnings = FALSE)
p_corr <- ggcorrplot(corr_mat, type = "lower", lab = TRUE, title = "Correlation Matrix")
ggsave(file.path("outputs", "correlation_matrix.png"), p_corr, width = 6.5, height = 5, dpi = 300)