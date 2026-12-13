# ============================================================================
# COMPLETE ALL-IN-ONE REVISED R SCRIPT: Phase-Dependent Associations of CAI
# Reads data.jsonl + dataset_A_Raw_data.csv directly in R
# Companion script: CAI_Additional_Analyses.R (Section 5.8 sensitivity analyses; reads dataset_A_Raw_data.csv)
# To run: place data.jsonl and dataset_A_Raw_data.csv in one folder, set it as the working directory (see Section 1), and source this file.
#
# Addresses All Major & Minor Reviewer Comments:
#   - True Average Marginal Effects (AME) via {marginaleffects} (Major #6)
#   - Benjamini-Hochberg (BH) multiple-testing corrections (Major #8)
#   - Linear Mixed-Effects Models for formal phase interaction tests (Major #5)
#   - Timestamp/module-sliced pre-exam behavior rates (Major #4)
#   - Selection bias check (included N=110 vs excluded N=93) (Major #11)
#   - Semester confounder check (f24 vs s25) & a1-a7 construct validity (Major #2, #10)
#   - All original sensitivity checks (ilr, min interactions, z-scores, outlier, VIF)
# ============================================================================

# Install any missing packages once if needed:
# install.packages(c("jsonlite", "tidyverse", "betareg", "marginaleffects",
#                    "lme4", "lmerTest", "car", "corrplot", "broom",
#                    "kableExtra", "patchwork", "psych", "compositions",
#                    "MASS", "quantreg", "lmtest"))

library(jsonlite)        # Stream data.jsonl directly in R
library(tidyverse)
library(betareg)         # Beta regression for bounded outcomes
library(marginaleffects) # True marginal effects on 0-1 scale (Major #6)
library(lme4)            # Mixed-effects models for phase interactions (Major #5)
library(lmerTest)        # p-values for mixed-effects models
library(car)             # VIF and outlier diagnostics
library(corrplot)        # Correlation visualization
library(broom)           # Tidy model outputs
library(kableExtra)      # Publication-ready tables
library(patchwork)       # Combining plots
library(psych)           # Cronbach's alpha
library(compositions)    # Isometric log-ratio (ilr) compositional check
library(MASS)            # Huber robust regression
library(quantreg)        # Quantile regression
library(lmtest)          # Breusch-Pagan & Durbin-Watson tests

# ============================================================================
# 1. SET WORKING DIRECTORY & STREAM data.jsonl IN R
# ============================================================================

# Set the working directory to the folder that contains data.jsonl and dataset_A_Raw_data.csv, e.g.:
# setwd("path/to/your/project/folder")
# (when running from RStudio, Session > Set Working Directory > To Source File Location also works)

cat("Streaming data.jsonl... (this takes ~5-15 seconds)\n")
con <- file("data.jsonl", "r")
raw_logs <- stream_in(con, verbose = FALSE)
close(con)

# Extract flat columns needed (dropping heavy nested 'messages' column to save RAM)
logs_clean <- tibble(
  userId    = raw_logs$userId,
  topic     = tolower(trimws(as.character(raw_logs$topic))),
  semester  = tolower(trimws(as.character(raw_logs$semester))),
  timestamp = raw_logs$timestamp,
  raw_label = raw_logs$llm_label$label
) %>%
  filter(!is.na(userId), !is.na(raw_label), raw_label != "None", raw_label != "") %>%
  mutate(
    broad_cat = tolower(trimws(sub(">.*$", "", raw_label))),
    broad_cat = gsub(" ", "_", broad_cat),
    broad_cat = ifelse(broad_cat %in% c("conceptual_questions", "contextual_questions",
                                        "editing_request", "misc", "off_topic",
                                        "provide_context", "verification", "writing_request"),
                       broad_cat, "misc")
  )

rm(raw_logs); gc()

cat("Valid labeled interactions loaded:", nrow(logs_clean), "\n")
cat("Unique students in StudyChat logs:", n_distinct(logs_clean$userId), "\n")
cat("Topics found:", paste(sort(unique(logs_clean$topic)), collapse = ", "), "\n")
cat("Semesters found:", paste(sort(unique(logs_clean$semester)), collapse = ", "), "\n\n")

# ============================================================================
# 2. COMPUTE SEMESTER-WIDE & MODULE-SLICED RATES FOR ALL 203 STUDENTS
# ============================================================================

all_categories <- c("conceptual_questions", "contextual_questions", "editing_request",
                    "misc", "off_topic", "provide_context", "verification", "writing_request")

compute_rates_df <- function(df_sub, prefix = "") {
  p <- ifelse(prefix == "", "", paste0(prefix, "_"))
  
  counts_wide <- df_sub %>%
    count(userId, broad_cat) %>%
    pivot_wider(names_from = broad_cat, values_from = n, values_fill = 0)
  
  for (cat in all_categories) {
    if (!cat %in% names(counts_wide)) counts_wide[[cat]] <- 0L
  }
  
  counts_mat <- as.matrix(counts_wide[, all_categories])
  turns <- rowSums(counts_mat)
  rates_mat <- counts_mat / pmax(turns, 1)
  
  out <- tibble(userId = counts_wide$userId, !!paste0(p, "total_turns") := turns)
  for (cat in all_categories) {
    out[[paste0(p, cat, "_count")]] <- counts_mat[, cat]
    out[[paste0(p, cat, "_rate")]]  <- rates_mat[, cat]
  }
  return(out)
}

# Semester-wide features for all 203 students
all_students_df <- compute_rates_df(logs_clean, prefix = "")

# Extract primary semester per student (f24 vs s25)
sem_df <- logs_clean %>%
  group_by(userId) %>%
  summarise(semester = names(sort(table(semester), decreasing = TRUE))[1], .groups = "drop")

all_students_df <- all_students_df %>% left_join(sem_df, by = "userId")

# Phase-sliced pre-exam modules:
# Module 1 (a1, a2) -> precedes Exam 1 (e1)
# Module 2 (a3, a4, a5) -> precedes Exam 2 (e2)
# Module 3 (a6, a7) -> precedes Exam 3 (e3)
phase_map <- list(
  pre_e1 = c("a1", "a2"),
  pre_e2 = c("a3", "a4", "a5"),
  pre_e3 = c("a6", "a7")
)

for (ph in names(phase_map)) {
  df_ph <- compute_rates_df(logs_clean %>% filter(topic %in% phase_map[[ph]]), prefix = ph)
  all_students_df <- all_students_df %>% left_join(df_ph, by = "userId")
  
  ph_cols <- setdiff(names(df_ph), "userId")
  all_students_df[ph_cols] <- lapply(all_students_df[ph_cols], function(x) replace_na(x, 0))
}

# ============================================================================
# 3. MERGE WITH EXISTING GRADES CSV & SEPARATE INCLUDED VS EXCLUDED COHORTS
# ============================================================================

existing_csv <- read.csv("dataset_A_Raw_data.csv", stringsAsFactors = FALSE)

grade_cols <- intersect(c("userId", "no_llm", "llm", "e1", "e2", "e3", 
                          "a1", "a2", "a3", "a4", "a5", "a6", "a7"), names(existing_csv))

data <- all_students_df %>%
  inner_join(existing_csv[, grade_cols], by = "userId")

excluded_df <- all_students_df %>%
  anti_join(existing_csv[, "userId", drop = FALSE], by = "userId")

cat("Analytical sample matched (N):", nrow(data), "\n")
cat("Excluded StudyChat cohort (N):", nrow(excluded_df), "\n\n")

write.csv(data, "dataset_A_revised.csv", row.names = FALSE)
write.csv(excluded_df, "excluded_studychat_summary.csv", row.names = FALSE)

adjust_for_beta <- function(x, epsilon = 0.001) {
  x <- ifelse(x > 1, 1, x)
  x <- ifelse(x == 0, epsilon, x)
  x <- ifelse(x == 1, 1 - epsilon, x)
  pmax(epsilon, pmin(1 - epsilon, x))
}

data <- data %>%
  mutate(
    student_id  = as.factor(userId),
    semester    = as.factor(semester),
    pos_rate    = conceptual_questions_rate + contextual_questions_rate + 
                  verification_rate + editing_request_rate,
    neg_rate_A  = writing_request_rate,
    neg_rate_B  = writing_request_rate + provide_context_rate,
    CAI_A       = pos_rate - neg_rate_A,
    CAI_B       = pos_rate - neg_rate_B,
    no_llm_orig = (e1 + e2 + e3) / 3,
    e1_orig     = e1,
    e2_orig     = e2,
    e3_orig     = e3,
    no_llm_adj  = adjust_for_beta(no_llm_orig),
    e1_adj      = adjust_for_beta(e1),
    e2_adj      = adjust_for_beta(e2),
    e3_adj      = adjust_for_beta(e3)
  )

rate_vars <- paste0(all_categories, "_rate")
rate_vars_pca <- setdiff(rate_vars, "misc_rate")

# ============================================================================
# 4. SELECTION BIAS CHECK (INCLUDED N=110 VS EXCLUDED N=93) & SEMESTER CHECK
# ============================================================================

cat("=== SELECTION BIAS CHECK: INCLUDED vs EXCLUDED COHORT ===\n")
bias_table <- bind_rows(lapply(c("total_turns", rate_vars), function(v) {
  wt <- wilcox.test(data[[v]], excluded_df[[v]])
  tibble(
    Variable        = v,
    Included_Mean   = mean(data[[v]], na.rm = TRUE),
    Included_Median = median(data[[v]], na.rm = TRUE),
    Excluded_Mean   = mean(excluded_df[[v]], na.rm = TRUE),
    Excluded_Median = median(excluded_df[[v]], na.rm = TRUE),
    Wilcoxon_p      = wt$p.value
  )
})) %>% mutate(P_adj_BH = p.adjust(Wilcoxon_p, method = "BH"))

print(kable(bias_table, digits = 4, caption = "Selection Bias Check: Included (N=110) vs Excluded (N=93)"))

cat("\n=== SEMESTER COMPARISON (Fall 2024 vs Spring 2025) ===\n")
sem_summary <- data %>%
  group_by(semester) %>%
  summarise(
    n           = n(),
    Mean_no_llm = mean(no_llm_orig, na.rm = TRUE),
    SD_no_llm   = sd(no_llm_orig, na.rm = TRUE),
    Mean_Turns  = mean(total_turns, na.rm = TRUE),
    .groups     = "drop"
  )
print(kable(sem_summary, digits = 3))
if (n_distinct(data$semester) > 1) {
  print(t.test(no_llm_orig ~ semester, data = data))
}

# ============================================================================
# 4b. DESCRIPTIVE STATISTICS (TABLES 1 AND 2)
# ============================================================================

cat("\n=== TABLE 1: DESCRIPTIVE STATISTICS ===\n")
t1_vars <- intersect(c("total_turns", "no_llm_orig", "e1", "e2", "e3", "CAI_A", "CAI_B"), names(data))
table1 <- bind_rows(lapply(t1_vars, function(v) tibble(
  Variable = v, Mean = mean(data[[v]], na.rm = TRUE), SD = sd(data[[v]], na.rm = TRUE),
  Min = min(data[[v]], na.rm = TRUE), Max = max(data[[v]], na.rm = TRUE))))
print(kable(table1, digits = 3))

cat("\n=== TABLE 2: BEHAVIOR RATES (MEAN, SD) ===\n")
t2_vars <- intersect(rate_vars, names(data))
table2 <- bind_rows(lapply(t2_vars, function(v) tibble(
  Behavior = v, Mean = mean(data[[v]], na.rm = TRUE), SD = sd(data[[v]], na.rm = TRUE))))
print(kable(table2, digits = 3))
cat("Total interactions in analytic sample:", sum(data$total_turns), "\n")

# ============================================================================
# 5. BIVARIATE CORRELATIONS (WITH BH CORRECTION) & CONSTRUCT VALIDITY (a1-a7)
# ============================================================================

cat("\n=== BIVARIATE CORRELATIONS WITH no_llm (BH-ADJUSTED) ===\n")
cor_results <- bind_rows(lapply(c(rate_vars, "CAI_A", "CAI_B", "total_turns"), function(v) {
  ct <- cor.test(data[[v]], data$no_llm_orig)
  tibble(Variable = v, r = as.numeric(ct$estimate), CI_Low = ct$conf.int[1], 
         CI_High = ct$conf.int[2], P_value = ct$p.value)
})) %>% mutate(P_adj_BH = p.adjust(P_value, method = "BH"))

print(kable(cor_results, digits = 3, caption = "Correlations with AI-Prohibited Exams (no_llm)"))

if ("llm" %in% names(data)) {
  cat("\n=== CONSTRUCT VALIDITY CHECK: CORRELATIONS WITH AI-ALLOWED ASSIGNMENTS (llm) ===\n")
  cor_llm <- bind_rows(lapply(c(rate_vars, "CAI_A", "CAI_B", "total_turns"), function(v) {
    ct <- cor.test(data[[v]], data$llm, use = "complete.obs")
    tibble(Variable = v, r_with_llm = as.numeric(ct$estimate), P_value = ct$p.value)
  })) %>% mutate(P_adj_BH = p.adjust(P_value, method = "BH"))
  print(kable(cor_llm, digits = 3, caption = "Correlations with AI-Allowed Assignments (llm)"))
}

# ============================================================================
# 6. PCA, OVERALL MODELS, DIRECT CAI MODELS, ABLATION & ILR CHECK
# ============================================================================

pca_result <- prcomp(data[, rate_vars_pca], scale. = TRUE, center = TRUE)
data$PC1 <- pca_result$x[, 1]
data$PC2 <- pca_result$x[, 2]
data$PC3 <- pca_result$x[, 3]

m1_ols     <- lm(no_llm_orig ~ total_turns, data = data)
m2_ols     <- lm(no_llm_orig ~ PC1 + PC2 + total_turns, data = data)
m3_beta    <- betareg(no_llm_adj ~ PC1 + PC2 + total_turns, data = data)
m_ablation <- betareg(no_llm_adj ~ pos_rate + neg_rate_A + total_turns, data = data)

m3_beta_sem <- if (n_distinct(data$semester) > 1) {
  betareg(no_llm_adj ~ PC1 + PC2 + total_turns + semester, data = data)
} else NULL

cat("\n=== OVERALL PCA BETA REGRESSION (MODEL 3) ===\n")
print(summary(m3_beta)$coefficients$mean)
print(avg_slopes(m3_beta))

if (!is.null(m3_beta_sem)) {
  cat("\n=== MODEL 3 CONTROLLING FOR SEMESTER ===\n")
  print(summary(m3_beta_sem)$coefficients$mean)
}

cat("\n=== ABLATION BETA REGRESSION ===\n")
print(summary(m_ablation)$coefficients$mean)
print(avg_slopes(m_ablation))
cat("Ablation pseudo-R2:", round(summary(m_ablation)$pseudo.r.squared, 4),
    "| AIC:", round(AIC(m_ablation), 2),
    "| phi:", round(coef(m_ablation, "precision"), 2), "\n")
# NOTE: avg_slopes() reports the average marginal effect per 1.00 change in the rate.
# The manuscript reports effects per +0.10, i.e., multiply these estimates by 0.10.
cat("Ablation AMEs per +0.10 in the rate:\n")
print(avg_slopes(m_ablation, variables = c("pos_rate", "neg_rate_A")) %>% as.data.frame() %>%
        dplyr::transmute(term, AME_per_0.10 = round(estimate * 0.10, 4),
                         CI_low = round(conf.low * 0.10, 4), CI_high = round(conf.high * 0.10, 4)))

# Direct CAI models
cai_model_A <- betareg(no_llm_adj ~ CAI_A + total_turns, data = data)
cai_model_B <- betareg(no_llm_adj ~ CAI_B + total_turns, data = data)

extract_betareg_summary <- function(mod, model_label) {
  s <- summary(mod)$coefficients$mean
  ci <- confint(mod)[rownames(s), ]
  data.frame(
    Model         = model_label,
    Predictor     = rownames(s),
    Beta_Logit    = s[, "Estimate"],
    SE_Logit      = s[, "Std. Error"],
    CI_Low_Logit  = ci[, 1],
    CI_High_Logit = ci[, 2],
    P_value       = s[, "Pr(>|z|)"],
    Pseudo_R2     = summary(mod)$pseudo.r.squared,
    AIC           = AIC(mod),
    row.names     = NULL
  )
}

cai_direct_table <- bind_rows(
  extract_betareg_summary(cai_model_A, "CAI-A (Conservative)"),
  extract_betareg_summary(cai_model_B, "CAI-B (Stricter)")
)
cat("\n=== DIRECT CAI BETA REGRESSION MODELS ===\n")
print(kable(cai_direct_table, digits = 4))

# ilr sensitivity analysis (placed after m3_beta)
comp_data <- as.matrix(data[, rate_vars_pca]) + 1e-5
comp_data <- comp_data / rowSums(comp_data)
ilr_mat <- ilr(comp_data)
for (i in 1:ncol(ilr_mat)) data[[paste0("ilr", i)]] <- ilr_mat[, i]
ilr_model <- betareg(no_llm_adj ~ ilr1 + ilr2 + ilr3 + ilr4 + ilr5 + ilr6 + total_turns, data = data)
cat("\nPCA Pseudo-R2:", round(summary(m3_beta)$pseudo.r.squared, 4),
    "| ilr Pseudo-R2:", round(summary(ilr_model)$pseudo.r.squared, 4), "\n")

# ============================================================================
# 7. PHASE-DEPENDENT BETA REGRESSION: SEMESTER-WIDE VS PRE-EXAM SLICED
# ============================================================================

run_phase_beta <- function(exam, predictors, phase_name, model_type) {
  beta_exam <- paste0(exam, "_adj")
  formula <- as.formula(paste(beta_exam, "~", paste(predictors, collapse = " + ")))
  model <- betareg(formula, data = data)
  coefs <- summary(model)$coefficients$mean
  ci_logit <- confint(model)[predictors, , drop = FALSE]
  ame <- avg_slopes(model, variables = predictors)
  
  bind_rows(lapply(predictors, function(pred) {
    ame_row <- ame[ame$term == pred, ]
    tibble(
      Window_Type      = model_type,
      Phase            = phase_name,
      Exam             = exam,
      Predictor        = pred,
      Beta_Logit       = coefs[pred, "Estimate"],
      SE_Logit         = coefs[pred, "Std. Error"],
      CI_Logit         = sprintf("[%.3f, %.3f]", ci_logit[pred, 1], ci_logit[pred, 2]),
      P_value          = coefs[pred, "Pr(>|z|)"],
      Delta_Score_0.10 = ame_row$estimate * 0.10,
      SE_Delta_0.10    = ame_row$std.error * 0.10,
      CI_Delta_Low     = ame_row$conf.low * 0.10,
      CI_Delta_High    = ame_row$conf.high * 0.10,
      Phi_Precision    = summary(model)$coefficients$precision["(phi)", "Estimate"],
      Pseudo_R2        = summary(model)$pseudo.r.squared
    )
  }))
}

# 7A. Semester-wide predictors with TRUE Marginal Effects
phase_sem_wide <- bind_rows(
  run_phase_beta("e1", c("conceptual_questions_rate", "writing_request_rate"), "Early", "Semester-Wide"),
  run_phase_beta("e2", "contextual_questions_rate", "Mid", "Semester-Wide"),
  run_phase_beta("e3", "provide_context_rate", "Late", "Semester-Wide")
) %>% mutate(P_adj_BH = p.adjust(P_value, method = "BH"))

# 7B. Pre-exam module-sliced predictors (a1-a2 -> e1, a3-a5 -> e2, a6-a7 -> e3)
phase_pre_exam <- bind_rows(
  run_phase_beta("e1", c("pre_e1_conceptual_questions_rate", "pre_e1_writing_request_rate"), "Early", "Pre-Exam Sliced"),
  run_phase_beta("e2", "pre_e2_contextual_questions_rate", "Mid", "Pre-Exam Sliced"),
  run_phase_beta("e3", "pre_e3_provide_context_rate", "Late", "Pre-Exam Sliced")
) %>% mutate(P_adj_BH = p.adjust(P_value, method = "BH"))

cat("\n=== PHASE BETA REGRESSION: SEMESTER-WIDE (TRUE MARGINAL EFFECTS) ===\n")
print(kable(phase_sem_wide %>% dplyr::select(Phase, Exam, Predictor, Beta_Logit, SE_Logit, P_value, P_adj_BH, Delta_Score_0.10, CI_Delta_Low, CI_Delta_High, Pseudo_R2), digits = 3))

cat("\n=== PHASE BETA REGRESSION: PRE-EXAM SLICED (TRUE MARGINAL EFFECTS) ===\n")
print(kable(phase_pre_exam %>% dplyr::select(Phase, Exam, Predictor, Beta_Logit, SE_Logit, P_value, P_adj_BH, Delta_Score_0.10, CI_Delta_Low, CI_Delta_High, Pseudo_R2), digits = 3))

# ============================================================================
# 8. MIXED-EFFECTS MODELS: FORMAL PHASE INTERACTION TESTS (Major #5)
# ============================================================================

cat("\n=== MIXED-EFFECTS PHASE INTERACTION TESTS (lmerTest) ===\n")

# Long dataset pairing each exam with its corresponding pre-exam module rate
data_long_sliced <- bind_rows(
  data %>% transmute(student_id, Phase = "Early_e1", Exam_Score = e1_orig,
                     conceptual = pre_e1_conceptual_questions_rate,
                     writing    = pre_e1_writing_request_rate,
                     contextual = pre_e1_contextual_questions_rate,
                     context    = pre_e1_provide_context_rate,
                     turns      = pre_e1_total_turns),
  data %>% transmute(student_id, Phase = "Mid_e2", Exam_Score = e2_orig,
                     conceptual = pre_e2_conceptual_questions_rate,
                     writing    = pre_e2_writing_request_rate,
                     contextual = pre_e2_contextual_questions_rate,
                     context    = pre_e2_provide_context_rate,
                     turns      = pre_e2_total_turns),
  data %>% transmute(student_id, Phase = "Late_e3", Exam_Score = e3_orig,
                     conceptual = pre_e3_conceptual_questions_rate,
                     writing    = pre_e3_writing_request_rate,
                     contextual = pre_e3_contextual_questions_rate,
                     context    = pre_e3_provide_context_rate,
                     turns      = pre_e3_total_turns)
) %>% mutate(Phase = factor(Phase, levels = c("Early_e1", "Mid_e2", "Late_e3")))

lmm_conc <- lmer(Exam_Score ~ conceptual * Phase + turns + (1 | student_id), data = data_long_sliced)
lmm_writ <- lmer(Exam_Score ~ writing * Phase + turns + (1 | student_id), data = data_long_sliced)
lmm_cont <- lmer(Exam_Score ~ contextual * Phase + turns + (1 | student_id), data = data_long_sliced)
lmm_prov <- lmer(Exam_Score ~ context * Phase + turns + (1 | student_id), data = data_long_sliced)

cat("\n--- Type III ANOVA Interaction p-values (Time-Varying Predictors) ---\n")
cat("1. Conceptual x Phase:\n"); print(anova(lmm_conc))
cat("2. Writing x Phase:\n");    print(anova(lmm_writ))
cat("3. Contextual x Phase:\n"); print(anova(lmm_cont))
cat("4. Provide Context x Phase:\n"); print(anova(lmm_prov))

extract_lmm_interactions <- function(mod, label) {
  s <- as.data.frame(summary(mod)$coefficients)
  s$Term <- rownames(s)
  s$Model <- label
  rownames(s) <- NULL
  s %>% dplyr::select(Model, Term, Estimate, `Std. Error`, df, `t value`, `Pr(>|t|)`)
}

lmm_summary_table <- bind_rows(
  extract_lmm_interactions(lmm_conc, "Conceptual Questions"),
  extract_lmm_interactions(lmm_writ, "Writing Requests"),
  extract_lmm_interactions(lmm_cont, "Contextual Questions"),
  extract_lmm_interactions(lmm_prov, "Provide Context")
)

# ============================================================================
# 9. INFLUENCE DIAGNOSTICS & SENSITIVITY CHECKS
# ============================================================================

cat("\n=== INFLUENCE DIAGNOSTICS: Mid-Phase Model ===\n")
mid_model <- lm(e2_orig ~ pre_e2_contextual_questions_rate, data = data)
cooks_d <- cooks.distance(mid_model)
influential_student <- which.max(cooks_d)
cat("Most influential row:", influential_student, "| Max Cook's D:", round(max(cooks_d), 4), "\n")

data_clean <- data[-influential_student, ]
clean_beta <- betareg(e2_adj ~ pre_e2_contextual_questions_rate, data = data_clean)
cat("Pre-exam Mid-Phase Beta without outlier: Beta =", round(coef(clean_beta)[2], 4),
    "| p =", round(summary(clean_beta)$coefficients$mean[2, 4], 4), "\n")

# Minimum interaction threshold sensitivity (on pre-exam sliced models)
thresholds <- c(1, 3, 5, 10)
results_min_interaction <- bind_rows(lapply(thresholds, function(thresh) {
  df_sub <- data %>% filter(total_turns >= thresh)
  m_pca  <- betareg(no_llm_adj ~ PC1 + PC2 + total_turns, data = df_sub)
  m_e1   <- betareg(e1_adj ~ pre_e1_conceptual_questions_rate + pre_e1_writing_request_rate, data = df_sub)
  m_e2   <- betareg(e2_adj ~ pre_e2_contextual_questions_rate, data = df_sub)
  m_e3   <- betareg(e3_adj ~ pre_e3_provide_context_rate, data = df_sub)
  
  data.frame(
    Threshold       = thresh,
    N_Students      = nrow(df_sub),
    N_Removed       = nrow(data) - nrow(df_sub),
    PCA_PseudoR2    = summary(m_pca)$pseudo.r.squared,
    Early_Conc_Beta = coef(m_e1)["pre_e1_conceptual_questions_rate"],
    Early_Conc_p    = summary(m_e1)$coefficients$mean["pre_e1_conceptual_questions_rate", 4],
    Mid_Cont_Beta   = coef(m_e2)["pre_e2_contextual_questions_rate"],
    Mid_Cont_p      = summary(m_e2)$coefficients$mean["pre_e2_contextual_questions_rate", 4],
    Late_Prov_Beta  = coef(m_e3)["pre_e3_provide_context_rate"],
    Late_Prov_p     = summary(m_e3)$coefficients$mean["pre_e3_provide_context_rate", 4]
  )
}))
print(kable(results_min_interaction, digits = 4, caption = "Minimum Interaction Threshold Sensitivity"))

# Bonus score Z-score sensitivity
data <- data %>%
  mutate(
    e1_z = as.numeric(scale(e1_orig)),
    e2_z = as.numeric(scale(e2_orig)),
    e3_z = as.numeric(scale(e3_orig))
  )

bonus_z_table <- bind_rows(
  tidy(lm(e1_z ~ pre_e1_conceptual_questions_rate + pre_e1_writing_request_rate, data = data), conf.int = TRUE) %>% mutate(Phase = "Early (e1_z)"),
  tidy(lm(e2_z ~ pre_e2_contextual_questions_rate, data = data), conf.int = TRUE) %>% mutate(Phase = "Mid (e2_z)"),
  tidy(lm(e3_z ~ pre_e3_provide_context_rate, data = data), conf.int = TRUE) %>% mutate(Phase = "Late (e3_z)")
) %>% filter(term != "(Intercept)") %>%
  dplyr::select(Phase, Predictor = term, Beta_Z = estimate, SE = std.error, CI_Low = conf.low, CI_High = conf.high, P_value = p.value)

print(kable(bonus_z_table, digits = 4, caption = "Bonus Score Z-Score Sensitivity (Pre-Exam Sliced)"))

# ============================================================================
# 10. PUBLICATION-READY VISUALIZATIONS (FIGURES 2, 3 & MARGINAL EFFECTS)
# ============================================================================

# --- Figure 2: Clean Scree Plot (replaces raw "pca_result" title) ---
png("Figure2_Scree_Plot.png", width = 2000, height = 1500, res = 300)
par(mar = c(4.5, 4.5, 3, 1.5))
eig_vals <- pca_result$sdev^2
plot(seq_along(eig_vals), eig_vals, type = "b", pch = 19, lwd = 2,
     xlab = "Principal Component",
     ylab = "Eigenvalue (Variance)",
     main = "Scree Plot of Principal Component Variances",
     xaxt = "n", ylim = c(0, max(eig_vals) * 1.15))
axis(1, at = seq_along(eig_vals), labels = paste0("PC", seq_along(eig_vals)))
abline(h = 1, lty = 2, col = "darkgray")
dev.off()

# --- Clean, Spacious Figure 3 (Correlation Heatmap) ---
cor_vars <- data %>%
  mutate(no_llm = if ("no_llm_orig" %in% names(.)) no_llm_orig else no_llm) %>%
  dplyr::select(
    `Exam Score (no_llm)`  = no_llm,
    `Conceptual Questions` = conceptual_questions_rate,
    `Contextual Questions` = contextual_questions_rate,
    `Editing Requests`     = editing_request_rate,
    `Off-Topic`            = off_topic_rate,
    `Provide Context`      = provide_context_rate,
    `Verification`         = verification_rate,
    `Writing Requests`     = writing_request_rate,
    `Total Turns`          = total_turns
  )

cor_mat <- stats::cor(cor_vars, use = "complete.obs")

# 1. Open a larger pop-out window on Windows so it isn't squeezed into the RStudio pane
if (.Platform$OS.type == "windows") windows(width = 9, height = 8)

corrplot(cor_mat,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         number.cex = 0.85,
         tl.col = "black",
         tl.srt = 35,
         tl.cex = 0.95,
         cl.cex = 0.85,
         diag = TRUE,
         mar = c(0, 0, 2.5, 0),
         title = "Correlation Matrix: AI Tutor Behaviors and Exam Performance (N = 110)")

# 2. Save a crisp, large 300-DPI PNG directly for your Word document
png("Figure3_Correlation_Heatmap.png", width = 2800, height = 2500, res = 300)
corrplot(cor_mat,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         number.cex = 0.85,
         tl.col = "black",
         tl.srt = 35,
         tl.cex = 0.95,
         cl.cex = 0.85,
         diag = TRUE,
         mar = c(0, 0, 2.5, 0),
         title = "Correlation Matrix: AI Tutor Behaviors and Exam Performance (N = 110)")
dev.off()





# --- Supplementary / Response Figure: Pre-Exam Marginal Effects ---
plot_me <- phase_pre_exam %>%
  mutate(
    Predictor_Label = case_when(
      grepl("conceptual", Predictor) ~ "Conceptual Questions",
      grepl("writing", Predictor)    ~ "Writing Requests",
      grepl("contextual", Predictor) ~ "Contextual Questions",
      grepl("provide", Predictor)    ~ "Provide Context",
      TRUE ~ Predictor
    ),
    Phase = factor(Phase, levels = c("Early", "Mid", "Late")),
    Sig_Label = case_when(
      P_adj_BH < 0.001 ~ "***",
      P_adj_BH < 0.01  ~ "**",
      P_adj_BH < 0.05  ~ "*",
      P_value < 0.05   ~ "* (unadj.)",
      TRUE ~ "ns"
    )
  )

p_me <- ggplot(plot_me, aes(x = Predictor_Label, y = Delta_Score_0.10, color = Phase)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 3.5) +
  geom_errorbar(aes(ymin = CI_Delta_Low, ymax = CI_Delta_High), width = 0.18, linewidth = 0.9) +
  geom_text(aes(label = sprintf("%+.3f (%s)", Delta_Score_0.10, Sig_Label)),
            vjust = -1.2, size = 3.5, show.legend = FALSE) +
  facet_wrap(~ Phase, scales = "free_x") +
  labs(
    title = "Average Marginal Effects of Pre-Exam AI Behaviors Across Course Phases",
    subtitle = "Estimated change in exam score (0–1 scale) for a +0.10 increase in pre-exam behavior rate (with 95% CIs)",
    x = NULL,
    y = "Marginal Effect on Exam Score (Δ for +0.10 Rate)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none",
        strip.text = element_text(face = "bold", size = 11),
        axis.text.x = element_text(angle = 15, hjust = 1))

ggsave("revised_phase_marginal_effects.png", p_me, width = 10, height = 5.5, dpi = 300)


par(mar = c(4.5, 4.5, 3, 1.5))
eig_vals <- pca_result$sdev^2
plot(seq_along(eig_vals), eig_vals, type = "b", pch = 19, lwd = 2,
     xlab = "Principal Component",
     ylab = "Eigenvalue (Variance)",
     main = "Scree Plot of Principal Component Variances",
     xaxt = "n", ylim = c(0, max(eig_vals) * 1.15))
axis(1, at = seq_along(eig_vals), labels = paste0("PC", seq_along(eig_vals)))
abline(h = 1, lty = 2, col = "darkgray")

corrplot(cor_mat,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         number.cex = 0.78,
         tl.col = "black",
         tl.srt = 45,
         tl.cex = 0.85,
         diag = TRUE,
         mar = c(0, 0, 2, 0),
         title = "Correlation Matrix: AI Tutor Behaviors and Exam Performance (N = 110)")

print(p_me)

# ============================================================================
# 11. EXPORT ALL REVISED TABLES FOR MANUSCRIPT
# ============================================================================

write.csv(bias_table, "revised_selection_bias_check.csv", row.names = FALSE)
write.csv(cor_results, "revised_correlations_BH.csv", row.names = FALSE)
write.csv(cai_direct_table, "revised_cai_direct_models.csv", row.names = FALSE)
write.csv(phase_sem_wide, "revised_phase_semester_wide_AME.csv", row.names = FALSE)
write.csv(phase_pre_exam, "revised_phase_pre_exam_sliced_AME.csv", row.names = FALSE)
write.csv(lmm_summary_table, "revised_mixed_effects_interactions.csv", row.names = FALSE)
write.csv(results_min_interaction, "revised_min_interaction_sensitivity.csv", row.names = FALSE)
write.csv(bonus_z_table, "revised_bonus_zscore_sensitivity.csv", row.names = FALSE)

cat("\nALL REVISED ANALYSES AND CSV EXPORTS COMPLETE!\n")
