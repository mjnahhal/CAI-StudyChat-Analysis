# ============================================================================
# CAI_Additional_Analyses.R
# Additional analyses for the Cogent Education revision.
# Input: dataset_A_Raw_data.csv (110 students; rates, exam scores a1-a7)
# Needs: betareg (no marginaleffects needed; AMEs and delta-method CIs are computed by hand)
# ============================================================================
suppressMessages(library(betareg))
d <- read.csv("dataset_A_Raw_data.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
adj <- function(x, e = 0.001) { x <- ifelse(x > 1, 1, x); x <- ifelse(x == 0, e, x); x <- ifelse(x == 1, 1 - e, x); pmax(e, pmin(1 - e, x)) }
d$pos  <- with(d, conceptual_questions_rate + contextual_questions_rate + verification_rate + editing_request_rate)
d$negA <- d$writing_request_rate
d$negB <- d$writing_request_rate + d$provide_context_rate
d$CAI_A <- d$pos - d$negA
d$CAI_B <- d$pos - d$negB
d$CAI_C <- d$pos - d$provide_context_rate                        # writing requests neutral
d$CAI_D <- d$pos + d$writing_request_rate - d$provide_context_rate # writing requests autonomy-supportive (post hoc)
d$no_llm_adj <- adj((d$e1 + d$e2 + d$e3) / 3)
for (e in c("e1", "e2", "e3")) d[[paste0(e, "_adj")]] <- adj(d[[e]])

# Average marginal effect (change in score per +0.10 in `var`) with delta-method 95% CI
ame <- function(m, var, delta = 0.10) {
  b <- coef(m, "mean"); V <- vcov(m, "mean"); X <- model.matrix(m, "mean")
  f <- function(b) mean(b[var] * plogis(X %*% b) * (1 - plogis(X %*% b))) * delta
  est <- f(b); g <- sapply(seq_along(b), function(i) { h <- 1e-6; bb <- b; bb[i] <- bb[i] + h; (f(bb) - est) / h })
  se <- sqrt(as.numeric(t(g) %*% V %*% g)); c(est = est, lo = est - 1.96 * se, hi = est + 1.96 * se)
}
tidy1 <- function(m, var) {
  s <- summary(m)$coefficients$mean[var, ]
  a <- ame(m, var)
  data.frame(beta = s[1], se = s[2], p = s[4], AME = a["est"], AME_lo = a["lo"], AME_hi = a["hi"],
             pseudoR2 = m$pseudo.r.squared, AIC = AIC(m), phi = coef(m, "precision"), row.names = NULL)
}
cat("\n=== A. REPLICATION CHECK (should match Tables 5-6) ===\n")
for (v in c("CAI_A", "CAI_B")) print(cbind(model = v, tidy1(betareg(as.formula(paste("no_llm_adj ~", v, "+ total_turns")), data = d), v)))
print(cbind(model = "ablation: pos", tidy1(betareg(no_llm_adj ~ pos + negA + total_turns, data = d), "pos")))
print(cbind(model = "ablation: negA", tidy1(betareg(no_llm_adj ~ pos + negA + total_turns, data = d), "negA")))
m <- betareg(e1_adj ~ conceptual_questions_rate + writing_request_rate, data = d)
print(rbind(cbind(model = "e1 conceptual", tidy1(m, "conceptual_questions_rate")), cbind(model = "e1 writing", tidy1(m, "writing_request_rate"))))
print(cbind(model = "e2 contextual", tidy1(betareg(e2_adj ~ contextual_questions_rate, data = d), "contextual_questions_rate")))
print(cbind(model = "e3 provide_context", tidy1(betareg(e3_adj ~ provide_context_rate, data = d), "provide_context_rate")))

cat("\n=== B. ALTERNATIVE CAI SPECIFICATIONS (post hoc, exploratory) ===\n")
for (v in c("CAI_A", "CAI_B", "CAI_C", "CAI_D")) print(cbind(model = v, tidy1(betareg(as.formula(paste("no_llm_adj ~", v, "+ total_turns")), data = d), v)))

cat("\n=== C. FULL FAMILY: single-predictor beta regressions, 7 behavior rates x 3 exams (21 tests) ===\n")
rates <- c("conceptual_questions_rate", "contextual_questions_rate", "writing_request_rate", "provide_context_rate",
           "verification_rate", "editing_request_rate", "off_topic_rate")
fam <- do.call(rbind, lapply(c("e1", "e2", "e3"), function(e) do.call(rbind, lapply(rates, function(v) {
  m <- betareg(as.formula(paste0(e, "_adj ~ ", v)), data = d); cbind(exam = e, predictor = v, tidy1(m, v)) }))))
fam$BH_21 <- p.adjust(fam$p, "BH"); fam$Holm_21 <- p.adjust(fam$p, "holm")
fam4 <- fam[fam$predictor %in% rates[1:4], ]; fam4$BH_12 <- p.adjust(fam4$p, "BH"); fam4$Holm_12 <- p.adjust(fam4$p, "holm")
print(fam[, c("exam", "predictor", "beta", "se", "p", "AME", "BH_21", "Holm_21")], digits = 3)
cat("\n--- 4 behaviors x 3 exams (12 tests) ---\n"); print(fam4[, c("exam", "predictor", "beta", "p", "AME", "BH_12", "Holm_12")], digits = 3)

cat("\n=== D. ADJUSTING FOR PRIOR PERFORMANCE / ASSIGNMENT SCORE (llm) ===\n")
for (sp in list(c("e2", "contextual_questions_rate"), c("e3", "provide_context_rate"))) {
  v <- sp[2]; m0 <- betareg(as.formula(paste0(sp[1], "_adj ~ ", v)), data = d); m1 <- betareg(as.formula(paste0(sp[1], "_adj ~ ", v, " + e1")), data = d)
  print(rbind(cbind(model = paste(sp[1], "unadjusted"), tidy1(m0, v)), cbind(model = paste(sp[1], "+ e1"), tidy1(m1, v))), digits = 3)
}
m <- betareg(e3_adj ~ provide_context_rate + e1 + e2, data = d); print(cbind(model = "e3 + e1 + e2", tidy1(m, "provide_context_rate")), digits = 3)
for (spec in list(list("no_llm_adj", c("pos", "negA", "total_turns", "llm"), c("pos", "negA")),
                  list("e1_adj", c("conceptual_questions_rate", "writing_request_rate", "llm"), c("conceptual_questions_rate", "writing_request_rate")),
                  list("e3_adj", c("provide_context_rate", "llm"), "provide_context_rate"))) {
  m <- betareg(as.formula(paste(spec[[1]], "~", paste(spec[[2]], collapse = " + "))), data = d)
  for (v in spec[[3]]) print(cbind(model = paste(spec[[1]], "+ llm:", v), tidy1(m, v)), digits = 3)
}

cat("\n=== E. DESCRIPTIVES (Tables 1-2) and total interactions ===\n")
print(round(sapply(d[, c("total_turns", "no_llm", "e1", "e2", "e3", "CAI_A", "CAI_B")], function(x) c(mean = mean(x), sd = sd(x), min = min(x), max = max(x))), 3))
print(round(sapply(d[, c(rates, "misc_rate")], function(x) c(mean = mean(x), sd = sd(x))), 3)); cat("Total interactions in analytic sample:", sum(d$total_turns), "\n")
cat("VIF (OLS among the six behavior rates, excluding off_topic and misc; manuscript reports 8.70 for writing and 6.37 for conceptual):\n")
v6 <- d[, c("conceptual_questions_rate", "contextual_questions_rate", "writing_request_rate", "provide_context_rate", "verification_rate", "editing_request_rate")]
print(round(sapply(names(v6), function(n) 1 / (1 - summary(lm(v6[[n]] ~ ., data = v6[, setdiff(names(v6), n)]))$r.squared)), 2))

# ============================================================================
# F. SEMESTER-WIDE CHECKS REPORTED IN SECTIONS 5.6-5.7
# (the main script reports the pre-exam-sliced versions of these checks)
# ============================================================================
suppressMessages({library(lmerTest); library(MASS)})
cat("\n=== F1. SEMESTER-WIDE MIXED-EFFECTS MODELS (Behavior x Phase; 330 student-exam observations) ===\n")
long_sw <- function(pred) do.call(rbind, lapply(c("e1", "e2", "e3"), function(e)
  data.frame(id = d$userId, Phase = e, y = d[[e]], x = d[[pred]], turns = d$total_turns)))
for (p in c("conceptual_questions_rate", "writing_request_rate", "contextual_questions_rate", "provide_context_rate")) {
  l <- long_sw(p); l$Phase <- factor(l$Phase)
  a_int <- anova(lmer(y ~ x * Phase + turns + (1 | id), data = l))
  a_main <- anova(lmer(y ~ x + Phase + turns + (1 | id), data = l))
  cat(sprintf("%-27s interaction F(%d, %.0f) = %.2f, p = %.3f | main effect F(%d, %.0f) = %.2f, p = %.3f\n", p,
              a_int["x:Phase", "NumDF"], a_int["x:Phase", "DenDF"], a_int["x:Phase", "F value"], a_int["x:Phase", "Pr(>F)"],
              a_main["x", "NumDF"], a_main["x", "DenDF"], a_main["x", "F value"], a_main["x", "Pr(>F)"]))
}
cat("\n=== F2. MID-PHASE (e2 ~ contextual) INFLUENCE AND ROBUST CHECKS ===\n")
m_e2 <- lm(e2 ~ contextual_questions_rate, data = d); cd <- cooks.distance(m_e2); i <- which.max(cd)
cat("Max Cook's D:", round(max(cd), 3), "| studentized residual:", round(rstudent(m_e2)[i], 3), "| row:", i, "\n")
m_wo <- betareg(e2_adj ~ contextual_questions_rate, data = d[-i, ]); s <- summary(m_wo)$coefficients$mean
cat("Beta regression without that student: beta =", round(s[2, 1], 3), "| p =", round(s[2, 4], 3), "\n")
rb <- summary(rlm(e2 ~ contextual_questions_rate, data = d)); tval <- rb$coefficients[2, 3]
cat("Huber M-estimation: beta =", round(rb$coefficients[2, 1], 3), "| p (t, df = n - 2) =", round(2 * pt(-abs(tval), nrow(d) - 2), 3), "\n")
cat("\n=== F3. SEMESTER-WIDE SENSITIVITY: >= 5 INTERACTIONS; Z-SCORED EXAM OUTCOMES ===\n")
s5 <- d[d$total_turns >= 5, ]; cat("N after removing students with < 5 interactions:", nrow(s5), "\n")
for (spec in list(list("e1_adj", c("conceptual_questions_rate", "writing_request_rate")), list("e2_adj", "contextual_questions_rate"), list("e3_adj", "provide_context_rate"))) {
  m <- betareg(as.formula(paste(spec[[1]], "~", paste(spec[[2]], collapse = " + "))), data = s5); cf <- summary(m)$coefficients$mean
  print(round(cf[spec[[2]], c(1, 4), drop = FALSE], 4))
}
for (e in c("e1", "e2", "e3")) d[[paste0(e, "_z")]] <- as.numeric(scale(d[[e]]))
cat("Z-scored outcomes (OLS):\n")
print(round(summary(lm(e1_z ~ conceptual_questions_rate + writing_request_rate, data = d))$coefficients[2:3, c(1, 4)], 3))
print(round(summary(lm(e2_z ~ contextual_questions_rate, data = d))$coefficients[2, c(1, 4)], 3))
print(round(summary(lm(e3_z ~ provide_context_rate, data = d))$coefficients[2, c(1, 4)], 3))
