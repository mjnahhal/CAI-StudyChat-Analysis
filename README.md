# CAI-StudyChat-Analysis

**REPLICATION PACKAGE:** *Characterizing Student–AI Interaction Quality and Exploratory Exam-Phase Associations in AI-Assisted Learning*

* **Journal:** *Cogent Education* (Revision Submission ID: 263457186)
* **Repository:** (https://github.com/mjnahhal/CAI-StudyChat-Analysis.git)

## Overview
This repository contains the preprocessing scripts, statistical analysis code, merged analytical dataset, and variable definitions used to evaluate the Cognitive Autonomy Index (CAI) and multidimensional student–AI dialogue-act profiles in an undergraduate Artificial Intelligence course (Spring 2025, *N* = 110 matched students; 9,709 interactions drawn from the 16,851-interaction StudyChat dataset of 203 students). All analyses were conducted in R 4.4.3.

## Repository Contents
1. **`CAI_Revised_Complete_Analysis.R`**: Primary all-in-one R script. It streams the raw StudyChat logs (`data.jsonl`), merges student-level interaction counts with assessment grades, performs selection-bias checks (*N* = 110 included vs. *N* = 93 excluded), prints descriptive statistics (Tables 1–2), runs PCA and isometric log-ratio (`ilr`) compositional sensitivity checks, estimates OLS and beta regression models with delta-method Average Marginal Effects (AME), runs pre-exam module-sliced regressions (`a1–a2 -> e1`, `a3–a5 -> e2`, `a6–a7 -> e3`), fits linear mixed-effects interaction models (`Behavior × Phase`) using the module-sliced predictors, and produces the remaining tables (printed to the console and exported as CSV files) and Figures 2–3.
2. **`CAI_Additional_Analyses.R`**: Supplementary script that reads `dataset_A_Raw_data.csv` and reproduces:
   * (A) A replication check of the main models (Tables 5–6);
   * (B–E) Section 5.8: alternative CAI weightings (`CAI-C` and post hoc `CAI-D`), Benjamini–Hochberg and Holm corrections across 12 and 21 single-predictor tests (Table 9), models adjusted for prior exam scores (`e1`, `e2`) and the AI-allowed assignment score (`llm`), and descriptive statistics (Tables 1–2);
   * (F) Semester-wide checks reported in Sections 5.6–5.7: `Behavior × Phase` mixed-effects models with semester-wide predictors, Cook's *D* and Huber robust-regression checks for Exam 2, sensitivity analysis excluding students with fewer than 5 interactions, and *z*-scored outcomes.
3. **`dataset_A_Raw_data.csv`**: Student-level input file (*N* = 110): total interactions, dialogue-act counts and rates, CAI composites, and de-identified normalized assessment scores from the official StudyChat Dataset release (McNichols et al., 2026; CC BY 4.0) for the *N* = 110 Spring 2025 undergraduates who consented to share assessment data and matched across `data.jsonl` and the assessment CSV. Read by `CAI_Additional_Analyses.R` and by the merge step of `CAI_Revised_Complete_Analysis.R`.
4. **`dataset_A_revised.csv`**: Output of `CAI_Revised_Complete_Analysis.R`: the merged analytical dataset (*N* = 110) adding the `semester` variable, CAI variants A and B, and the module-sliced (`pre_e1_*`, `pre_e2_*`, `pre_e3_*`) counts and rates.
5. **`README.md`**: This documentation file.

## Raw Data Source (External)
* **Conversation Logs (`data.jsonl`):** Sourced from the publicly available StudyChat Dataset created by McNichols et al. (LAK '26), licensed under Creative Commons Attribution 4.0 International (CC BY 4.0): https://huggingface.co/datasets/wmcnicho/StudyChat
* **Assessment Scores (`dataset_A_Raw_data.csv`):** De-identified normalized assessment scores from the official StudyChat Dataset release (McNichols et al., 2026; CC BY 4.0) for the *N* = 110 Spring 2025 undergraduates who consented to share assessment data and matched across `data.jsonl` and the assessment CSV.

## Variable Definitions (`dataset_A_revised.csv` unless noted)
### Identifiers & Cohort Metadata
* `userId`: De-identified unique student identifier.
* `semester`: Course term (`s25` = Spring 2025; 100% of *N* = 110). *(Added by `CAI_Revised_Complete_Analysis.R`; not in `dataset_A_Raw_data.csv`.)*

### Assessment Outcomes *(Normalized scale; `e2` max = 1.05 with bonus)*
* `e1`: Exam 1 score (Week 5; foundational concepts; AI-prohibited).
* `e2`: Exam 2 score (Week 10; intermediate applications; AI-prohibited).
* `e3`: Exam 3 score (Week 15; integrative synthesis; AI-prohibited).
* `no_llm`: Mean of AI-prohibited exams `(e1 + e2 + e3) / 3`.
* `a1 ... a7`: Programming assignments 1–7 (AI-allowed).
* `llm`: Mean of AI-allowed assignments `(a1 + ... + a7) / 7`.

### Usage Volume & Dialogue-Act Rates *(Sum to 1.00 across all 8 categories)*
* `total_turns`: Total labeled student–AI interactions across the semester.
* `conceptual_questions_rate`: Proportion of general/conceptual "why" questions (`POS`).
* `contextual_questions_rate`: Proportion of assignment-specific troubleshooting questions (`POS`).
* `verification_rate`: Proportion of prompts asking AI to verify student work (`POS`).
* `editing_request_rate`: Proportion of prompts asking AI to revise/edit student text/code (`POS`).
* `writing_request_rate`: Proportion of prompts requesting generated code/text/explanations (`NEG`).
* `provide_context_rate`: Proportion of prompts providing assignment context, constraints, or error reports (Neutral in `CAI-A`; `NEG` in `CAI-B`).
* `off_topic_rate`: Proportion of off-topic/social turns (Excluded from CAI).
* `misc_rate`: Proportion of miscellaneous turns (0.2% mean; excluded from CAI & PCA).

### Composite Cognitive Autonomy Index (CAI) Variants
* `pos_rate`: `conceptual_questions_rate + contextual_questions_rate + verification_rate + editing_request_rate`
* `neg_rate_A`: `writing_request_rate`
* `neg_rate_B`: `writing_request_rate + provide_context_rate`
* `CAI_A`: Conservative CAI (`pos_rate - neg_rate_A`).
* `CAI_B`: Stricter CAI (`pos_rate - neg_rate_B`).
* `CAI_C`: Post hoc sensitivity variant (`pos_rate - provide_context_rate`; writing requests neutral); computed in `CAI_Additional_Analyses.R`.
* `CAI_D`: Post hoc exploratory variant (`pos_rate + writing_request_rate - provide_context_rate`; writing requests treated as supportive); computed in `CAI_Additional_Analyses.R`. `CAI_C` and `CAI_D` were defined after examining the data and are not validated indices.

### Module-Sliced Pre-Exam Variables
* `pre_e1_*`: Interaction counts/rates restricted to Assignments `a1–a2` (preceding `e1`).
* `pre_e2_*`: Interaction counts/rates restricted to Assignments `a3–a5` (preceding `e2`).
* `pre_e3_*`: Interaction counts/rates restricted to Assignments `a6–a7` (preceding `e3`). Modules are assigned by the StudyChat `topic` label, not by interaction timestamps.

## How to Reproduce the Analyses
1. Place all repository files, plus `data.jsonl` (from StudyChat), in a single working directory.
2. Open R (version 4.4.3 or higher) and set the working directory to that folder (the scripts contain no hard-coded paths).
3. Install required CRAN packages if not already installed: `jsonlite`, `tidyverse`, `betareg`, `marginaleffects`, `lme4`, `lmerTest`, `car`, `corrplot`, `broom`, `kableExtra`, `patchwork`, `psych`, `compositions`, `MASS`, `quantreg`, `lmtest`.
4. Run `source("CAI_Revised_Complete_Analysis.R")` to print the tables, write the exported CSV files and Figures 2–3, and regenerate `dataset_A_revised.csv`. *(Requires `data.jsonl` and `dataset_A_Raw_data.csv`.)*
5. Run `source("CAI_Additional_Analyses.R")` to reproduce Section 5.8 (Tables 8–9) and the semester-wide checks in Sections 5.6–5.7. *(Requires only `dataset_A_Raw_data.csv`.)*

## License & Citation
* **Replication Code & Derived Dataset:** The R scripts (`CAI_Revised_Complete_Analysis.R`, `CAI_Additional_Analyses.R`) and processed analytical dataset (`dataset_A_revised.csv`) in this repository are dedicated to the public domain under **Creative Commons Zero v1.0 Universal (CC0 1.0)**.
* **Upstream Data Attribution:** Raw conversation logs and consented assessment scores are from the **StudyChat Dataset** (CC BY 4.0):
  > McNichols, H., Ikram, F., & Lan, A. (2026). The StudyChat Dataset: Analyzing Student Dialogues With ChatGPT in an Artificial Intelligence Course. *Proceedings of the 16th International Learning Analytics and Knowledge Conference (LAK '26)*, 53–63. https://huggingface.co/datasets/wmcnicho/StudyChat
