library(dplyr)
library(ggplot2)
library(stringr)
library(tidyr)

# =============================================================================
# Load data
# =============================================================================
human <- read.csv("data/contributors_quan.csv", check.names = FALSE)
llm   <- read.csv("llm_responses_100.csv", check.names = FALSE)

dir.create("cross_plots", showWarnings = FALSE)

# =============================================================================
# Helper: Standardise LLM answers (fix case mismatches)
# =============================================================================
standardise_answer <- function(x, valid_options) {
  x <- str_trim(x)
  matched <- valid_options[match(tolower(x), tolower(valid_options))]
  ifelse(is.na(matched), x, matched)
}

# =============================================================================
# ORDINAL QUESTION PAIRS
# =============================================================================

likert_options <- c("Never", "Occasionally", "Often", "Always")
factor_options <- c("Negatively", "Does not affect me", "Positively")

ordinal_pairs <- list(
  list(label = "PR: Source Code only",
       h_col = "I.contribute.pull.requests.containing.exclusively...Source.code",
       l_col = "I contribute pull requests containing exclusively source code: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "PR: Test Code only",
       h_col = "I.contribute.pull.requests.containing.exclusively...Test.code",
       l_col = "I contribute pull requests containing exclusively Test code: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "PR: Documentation only",
       h_col = "I.contribute.pull.requests.containing.exclusively...Documentation",
       l_col = "I contribute pull requests containing exclusively Documentation: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "PR: Source + Test",
       h_col = "I.contribute.pull.requests.containing.exclusively...Source.code...Test.code",
       l_col = "I contribute pull requests containing exclusively Source Code + Test code: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "PR: Source + Docs",
       h_col = "I.contribute.pull.requests.containing.exclusively...Source.code...Documentation",
       l_col = "I contribute pull requests containing exclusively Source code + Documentation: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "PR: Test + Docs",
       h_col = "I.contribute.pull.requests.containing.exclusively...Test.code...Documentation",
       l_col = "I contribute pull requests containing exclusively Test code + Documentation: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "PR: Source + Test + Docs",
       h_col = "I.contribute.pull.requests.containing.exclusively...Source.Code..Test.code.and.Documentation",
       l_col = "I contribute pull requests containing exclusively Source code, Test code and Documentation: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "Before PR: Communicate changes",
       h_col = "Before.starting.to.work.on.a.pull.request..I...Communicate.my.changes.to.the.project.core.team",
       l_col = "Before Starting to work on a pull request, I communicate my intended changes with the project core team: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "Before PR: Lookup guidelines",
       h_col = "Before.starting.to.work.on.a.pull.request..I...Lookup.project.pull.request.guidelines",
       l_col = "Before Starting to work on a pull request, I Lookup project pull request guidelines: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "Before PR: Lookup open issues",
       h_col = "Before.starting.to.work.on.a.pull.request..I...Lookup.for.open.issues.related.to.my.changes",
       l_col = "Before Starting to work on a pull request, I Lookup for open issues related to my intended changes: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "Before PR: Check similar PRs",
       h_col = "Before.starting.to.work.on.a.pull.request..I...Check.whether.similar.pull.requests.were.processed.recently",
       l_col = "Before Starting to work on a pull request, I check whether similar pull requests were merged/rejected recently: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "Before PR: Check branches/forks",
       h_col = "Before.starting.to.work.on.a.pull.request..I...Check.other.project.branches..or.forks..for.related.features",
       l_col = "Before Starting to work on a pull request, I check other project branches or forks for features related to my pull request: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "Before PR: Check discussions",
       h_col = "Before.starting.to.work.on.a.pull.request..I...Check.project.discussions..emails.forums.IRC..for.related.topics",
       l_col = "Before Starting to work on a pull request, I check project discussions (emails/forums/IRC) for topics related to my pull request: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "Before PR: Assigned by leader",
       h_col = "Before.starting.to.work.on.a.pull.request..I...Get.assigned.some.work.by.my.project.leader",
       l_col = "Before Starting to work on a pull request, I get some work assigned by my project leader: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "Submit PR: Format per guidelines",
       h_col = "When.I.am.ready.to.submit.a.pull.request..I...Format.it.according.to.project.guidelines",
       l_col = "When I am ready to submit a pull request, I Format the pull request according to project guidelines: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "Submit PR: Run tests",
       h_col = "When.I.am.ready.to.submit.a.pull.request..I...Run.the.tests.against.it",
       l_col = "When I am ready to submit a pull request, I run the tests against my pull request: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "Submit PR: Check similar PRs",
       h_col = "When.I.am.ready.to.submit.a.pull.request..I...Check.whether.similar.pull.requests.were.processed.recently",
       l_col = "When I am ready to submit a pull request, I check whether similar pull requests were merged/rejected recently: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "Submit PR: Check branches/forks",
       h_col = "When.I.am.ready.to.submit.a.pull.request..I...Check.other.project.branches..or.forks..for.features.related.to.my.pull.request",
       l_col = "When I am ready to submit a pull request, I check other project branches (or forks) for features related to my pull request: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "Submit PR: Check discussions",
       h_col = "When.I.am.ready.to.submit.a.pull.request..I...Check.project.discussions.for.topics.related.to.it",
       l_col = "When I am ready to submit a pull request, I  check project discussions (emails/forums/IRC) for topics related to my pull request: Answer with only one of the following: (Never, Occasionally, Often, Always)",
       options = likert_options),
  list(label = "Factor: Project roadmap",
       h_col = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Existence.of.project.roadmap",
       l_col = "How does the following factor affect your decision to contribute to a project: Existence of project roadmap. Answer with only one of the following: (Negatively, Does not affect me, positively)",
       options = factor_options),
  list(label = "Factor: Contributor guidelines",
       h_col = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Existence.of.contributor.guidelines",
       l_col = "How does the following factor affect your decision to contribute to a project: Existence of contributor guidelines. Answer with only one of the following: (Negatively, Does not affect me, positively)",
       options = factor_options),
  list(label = "Factor: Issue tracking system",
       h_col = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Existence.of.issue.tracking.system",
       l_col = "How does the following factor affect your decision to contribute to a project: Existence of issue tracking system (Github or other). Answer with only one of the following: (Negatively, Does not affect me, positively)",
       options = factor_options),
  list(label = "Factor: Code review process",
       h_col = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Existence.of.code.review.process",
       l_col = "How does the following factor affect your decision to contribute to a project: Existence of code review process. Answer with only one of the following: (Negatively, Does not affect me, positively)",
       options = factor_options),
  list(label = "Factor: Many open PRs",
       h_col = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Large.numbers.of.already.open.pull.requests",
       l_col = "How does the following factor affect your decision to contribute to a project: large numbers of already open pull requests. Answer with only one of the following: (Negatively, Does not affect me, positively)",
       options = factor_options),
  list(label = "Factor: Project is famous",
       h_col = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Project.is.famous",
       l_col = "How does the following factor affect your decision to contribute to a project: Project is famous (large number of forkes/stars). Answer with only one of the following: (Negatively, Does not affect me, positively)",
       options = factor_options),
  list(label = "Factor: Project is active",
       h_col = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Project.is.very.active",
       l_col = "How does the following factor affect your decision to contribute to a project: Project is very active (pushes, pull requests, issues are being processed daily). Answer with only one of the following: (Negatively, Does not affect me, positively)",
       options = factor_options)
)

# =============================================================================
# Run BOTH Mann-Whitney U AND Chi-squared for all ordinal pairs
# =============================================================================
cat("=== MANN-WHITNEY U + CHI-SQUARED TESTS ===\n\n")
cat(sprintf("%-35s  %-12s %-12s %-8s  %-12s %-12s %-8s\n",
            "Question", "MW U", "MW p", "MW sig", "Chi2", "Chi2 p", "Chi2 sig"))
cat(paste(rep("-", 110), collapse = ""), "\n")

all_results <- data.frame(
  Question = character(),
  MW_U = numeric(),
  MW_p = numeric(),
  MW_effect_r = numeric(),
  MW_sig = character(),
  Chi2 = numeric(),
  Chi2_p = numeric(),
  Cramers_V = numeric(),
  Chi2_sig = character(),
  Human_median = numeric(),
  LLM_median = numeric(),
  stringsAsFactors = FALSE
)

for (i in seq_along(ordinal_pairs)) {
  pair <- ordinal_pairs[[i]]

  # Extract and encode
  h_raw <- human[[pair$h_col]]
  h_raw <- h_raw[!is.na(h_raw) & h_raw != ""]
  h_raw <- standardise_answer(h_raw, pair$options)
  h_numeric <- match(h_raw, pair$options)
  h_numeric <- h_numeric[!is.na(h_numeric)]

  l_raw <- llm[[pair$l_col]]
  l_raw <- l_raw[!is.na(l_raw) & l_raw != ""]
  l_raw <- standardise_answer(l_raw, pair$options)
  l_numeric <- match(l_raw, pair$options)
  l_numeric <- l_numeric[!is.na(l_numeric)]

  if (length(h_numeric) == 0 || length(l_numeric) == 0) {
    cat("SKIPPING", pair$label, "- no valid data\n")
    next
  }

  # --- Mann-Whitney U test ---
  mw_test <- wilcox.test(h_numeric, l_numeric, exact = FALSE, correct = TRUE)
  n_total <- length(h_numeric) + length(l_numeric)
  z_score <- qnorm(mw_test$p.value / 2)
  effect_r <- abs(z_score) / sqrt(n_total)
  mw_sig <- ifelse(mw_test$p.value < 0.001, "***",
            ifelse(mw_test$p.value < 0.01, "**",
            ifelse(mw_test$p.value < 0.05, "*", "ns")))

  # --- Chi-squared test (distribution shape) ---
  h_tbl <- table(factor(h_raw, levels = pair$options))
  l_tbl <- table(factor(l_raw, levels = pair$options))
  contingency <- rbind(Human = as.numeric(h_tbl), LLM = as.numeric(l_tbl))
  colnames(contingency) <- pair$options

  # Use simulated p-value to handle low expected counts
  chi_test <- chisq.test(contingency, simulate.p.value = TRUE, B = 10000)
  k <- min(nrow(contingency), ncol(contingency))
  cramers_v <- sqrt(chi_test$statistic / (sum(contingency) * (k - 1)))
  chi_sig <- ifelse(chi_test$p.value < 0.001, "***",
             ifelse(chi_test$p.value < 0.01, "**",
             ifelse(chi_test$p.value < 0.05, "*", "ns")))

  all_results <- rbind(all_results, data.frame(
    Question = pair$label,
    MW_U = round(mw_test$statistic, 1),
    MW_p = mw_test$p.value,
    MW_effect_r = round(effect_r, 3),
    MW_sig = mw_sig,
    Chi2 = round(chi_test$statistic, 2),
    Chi2_p = chi_test$p.value,
    Cramers_V = round(cramers_v, 3),
    Chi2_sig = chi_sig,
    Human_median = median(h_numeric),
    LLM_median = median(l_numeric),
    stringsAsFactors = FALSE
  ))

  cat(sprintf("%-35s  U=%-8.0f p=%-8.4f %-4s   X2=%-8.2f p=%-8.4f %-4s\n",
              pair$label, mw_test$statistic, mw_test$p.value, mw_sig,
              chi_test$statistic, chi_test$p.value, chi_sig))

  # --- Plot with BOTH test results ---
  h_df <- data.frame(Answer = factor(h_raw, levels = pair$options), Source = "Human")
  l_df <- data.frame(Answer = factor(l_raw, levels = pair$options), Source = "LLM")
  plot_df <- rbind(h_df, l_df)

  plot_pct <- plot_df %>%
    group_by(Source, Answer, .drop = FALSE) %>%
    summarise(n = n(), .groups = "drop") %>%
    group_by(Source) %>%
    mutate(pct = n / sum(n) * 100)

  subtitle_text <- sprintf(
    "Mann-Whitney: U=%.0f, p=%.4f, r=%.3f %s  |  Chi-squared: X2=%.2f, p=%.4f, V=%.3f %s",
    mw_test$statistic, mw_test$p.value, effect_r, mw_sig,
    chi_test$statistic, chi_test$p.value, cramers_v, chi_sig
  )

  p <- ggplot(plot_pct, aes(x = Answer, y = pct, fill = Source)) +
    geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
    geom_text(aes(label = paste0(round(pct, 1), "%")),
              position = position_dodge(width = 0.8), vjust = -0.5, size = 3) +
    scale_fill_manual(values = c("Human" = "#4C72B0", "LLM" = "#DD8452")) +
    labs(
      title = pair$label,
      subtitle = subtitle_text,
      x = "", y = "Percentage (%)", fill = "Source"
    ) +
    theme_minimal() +
    theme(
      axis.text.x   = element_text(angle = 20, hjust = 1, size = 9),
      plot.title     = element_text(face = "bold", size = 13),
      plot.subtitle  = element_text(size = 8, color = "grey30"),
      legend.position = "top"
    ) +
    ylim(0, max(plot_pct$pct) * 1.2)

  fname <- gsub("[^A-Za-z0-9_]", "_", pair$label)
  fname <- gsub("_+", "_", fname)
  ggsave(paste0("cross_plots/", sprintf("%02d", i), "_", fname, ".png"),
         plot = p, width = 9, height = 5, dpi = 150)
}

# =============================================================================
# CHI-SQUARED TEST: "Did you look up PR guidelines?"
# =============================================================================
cat("\n=== CHI-SQUARED: PR Guidelines Lookup ===\n\n")

h_guide <- human[["Did.you.look.up.for.the.project.s.pull.request.guidelines.at.least.once."]]
h_guide <- h_guide[!is.na(h_guide) & h_guide != ""]
h_guide_short <- case_when(
  str_detect(h_guide, "sufficient guidelines$")         ~ "Yes, sufficient",
  str_detect(tolower(h_guide), "insufficient")           ~ "Yes, insufficient",
  str_detect(tolower(h_guide), "no guidelines")          ~ "Yes, no guidelines",
  tolower(str_trim(h_guide)) == "no"                     ~ "No",
  TRUE                                                   ~ h_guide
)

l_guide <- llm[["Did you look up for the project's pull request guidelines at least once? Answer with only one of the following: (Yes and I did find sufficient guidelines, Yes and I did find guidelines but they were insufficient, yes but there were no guidelines, No)"]]
l_guide <- l_guide[!is.na(l_guide) & l_guide != ""]
l_guide <- str_trim(l_guide)
l_guide_short <- case_when(
  str_detect(tolower(l_guide), "sufficient guidelines$") ~ "Yes, sufficient",
  str_detect(tolower(l_guide), "insufficient")            ~ "Yes, insufficient",
  str_detect(tolower(l_guide), "no guidelines")           ~ "Yes, no guidelines",
  tolower(l_guide) == "no"                                ~ "No",
  TRUE                                                    ~ l_guide
)

guide_levels <- c("Yes, sufficient", "Yes, insufficient", "Yes, no guidelines", "No")

h_tbl <- table(factor(h_guide_short, levels = guide_levels))
l_tbl <- table(factor(l_guide_short, levels = guide_levels))
contingency <- rbind(Human = as.numeric(h_tbl), LLM = as.numeric(l_tbl))
colnames(contingency) <- guide_levels

cat("Contingency table:\n")
print(contingency)

chi_test <- chisq.test(contingency, simulate.p.value = TRUE, B = 10000)
n_total <- sum(contingency)
k <- min(nrow(contingency), ncol(contingency))
cramers_v <- sqrt(chi_test$statistic / (n_total * (k - 1)))
chi_sig <- ifelse(chi_test$p.value < 0.001, "***",
           ifelse(chi_test$p.value < 0.01, "**",
           ifelse(chi_test$p.value < 0.05, "*", "ns")))

cat(sprintf("\nChi-squared = %.2f,  p = %.6f,  Cramer's V = %.3f  %s\n",
            chi_test$statistic, chi_test$p.value, cramers_v, chi_sig))

h_df <- data.frame(Answer = factor(h_guide_short, levels = guide_levels), Source = "Human")
l_df <- data.frame(Answer = factor(l_guide_short, levels = guide_levels), Source = "LLM")
plot_df <- rbind(h_df, l_df)

plot_pct <- plot_df %>%
  group_by(Source, Answer, .drop = FALSE) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(Source) %>%
  mutate(pct = n / sum(n) * 100)

p_guide <- ggplot(plot_pct, aes(x = Answer, y = pct, fill = Source)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), "%")),
            position = position_dodge(width = 0.8), vjust = -0.5, size = 3) +
  scale_fill_manual(values = c("Human" = "#4C72B0", "LLM" = "#DD8452")) +
  labs(
    title = "Did you look up PR guidelines at least once?",
    subtitle = sprintf("Chi-squared = %.2f,  p = %.4f,  Cramer's V = %.3f  %s",
                        chi_test$statistic, chi_test$p.value, cramers_v, chi_sig),
    x = "", y = "Percentage (%)", fill = "Source"
  ) +
  theme_minimal() +
  theme(
    axis.text.x   = element_text(angle = 20, hjust = 1, size = 9),
    plot.title     = element_text(face = "bold", size = 13),
    plot.subtitle  = element_text(size = 9, color = "grey30"),
    legend.position = "top"
  ) +
  ylim(0, max(plot_pct$pct) * 1.2)

ggsave("cross_plots/27_Chi2_PR_guidelines_lookup.png", plot = p_guide, width = 8, height = 5, dpi = 150)

# =============================================================================
# CHI-SQUARED: "How do you contribute code?" (checkbox - per option)
# =============================================================================
cat("\n=== CHI-SQUARED: Contribute Code (per option) ===\n\n")

contribute_labels <- c("Commit to main", "Commit to other branches",
                        "Branch-to-branch PRs", "Only through PRs")

h_contribute_cols <- c(
  "How.do.you.contribute.code.to.the.project....I.have.commit.access.and.commit..to.the.main.branch",
  "How.do.you.contribute.code.to.the.project....I.have.commit.access.and.commit.to.other.branches",
  "How.do.you.contribute.code.to.the.project....I.have.commit.access.and.contribute.through.branch.to.branch.pull.requests",
  "How.do.you.contribute.code.to.the.project....I.only.contribute.to.the.project.through.pull.requests"
)

llm_contribute_col <- 'How do you contribute code to the project? Select all that apply: (I have commit access and commit  to the main branch, I have commit access and commit to other branches, I have commit access and contribute through branch-to-branch pull requests, I only contribute to the project through pull requests)'
llm_contribute_text <- tolower(llm[[llm_contribute_col]])

llm_patterns <- c("commit.*main branch", "commit to other branches",
                   "branch-to-branch|branch.to.branch", "only contribute.*through pull requests")

for (j in seq_along(contribute_labels)) {
  h_selected <- sum(!is.na(human[[h_contribute_cols[j]]]) & human[[h_contribute_cols[j]]] != "")
  h_not      <- nrow(human) - h_selected
  l_selected <- sum(str_detect(llm_contribute_text, llm_patterns[j]))
  l_not      <- nrow(llm) - l_selected

  cont <- matrix(c(h_selected, h_not, l_selected, l_not), nrow = 2, byrow = TRUE,
                  dimnames = list(c("Human", "LLM"), c("Selected", "Not selected")))

  test <- chisq.test(cont, correct = TRUE)
  n_t  <- sum(cont)
  cramv <- sqrt(test$statistic / (n_t * (min(dim(cont)) - 1)))
  sig <- ifelse(test$p.value < 0.001, "***",
         ifelse(test$p.value < 0.01, "**",
         ifelse(test$p.value < 0.05, "*", "ns")))

  cat(sprintf("%-30s  X2=%-8.2f  p=%-10.6f  V=%-6.3f  %s\n",
              contribute_labels[j], test$statistic, test$p.value, cramv, sig))
}

# =============================================================================
# SAVE SUMMARY CSV
# =============================================================================
write.csv(all_results, "cross_plots/test_summary.csv", row.names = FALSE)
cat("\nSummary table saved to cross_plots/test_summary.csv\n")

# =============================================================================
# SUMMARY HEATMAP: Both tests side by side
# =============================================================================
heatmap_data <- all_results %>%
  select(Question, MW_p, MW_sig, Chi2_p, Chi2_sig) %>%
  pivot_longer(cols = c(MW_p, Chi2_p), names_to = "Test", values_to = "p_value") %>%
  mutate(
    Test = ifelse(Test == "MW_p", "Mann-Whitney U", "Chi-squared"),
    sig  = ifelse(Test == "Mann-Whitney U", MW_sig, Chi2_sig),
    log_p = -log10(p_value),
    Question = factor(Question, levels = rev(unique(all_results$Question)))
  )

p_heatmap <- ggplot(heatmap_data, aes(x = Test, y = Question, fill = log_p)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = paste0("p=", formatC(p_value, format = "g", digits = 3),
                                "\n", sig)),
            size = 2.8) +
  scale_fill_gradient2(low = "white", mid = "#FDDBC7", high = "#B2182B",
                        midpoint = -log10(0.05),
                        name = "-log10(p)") +
  labs(
    title = "Statistical Significance: Human vs LLM Responses",
    subtitle = "Mann-Whitney U (central tendency) vs Chi-squared (distribution shape)  |  * p<0.05  ** p<0.01  *** p<0.001",
    x = "", y = ""
  ) +
  theme_minimal() +
  theme(
    axis.text.y    = element_text(size = 8),
    axis.text.x    = element_text(size = 10, face = "bold"),
    plot.title     = element_text(face = "bold", size = 13),
    plot.subtitle  = element_text(size = 8, color = "grey30"),
    legend.position = "right"
  )

ggsave("cross_plots/00_significance_heatmap.png", plot = p_heatmap, width = 12, height = 10, dpi = 150)

cat("\nAll cross-analysis plots saved to cross_plots/ folder!\n")
cat(sprintf("Mann-Whitney significant (p<0.05): %d / %d\n",
            sum(all_results$MW_p < 0.05), nrow(all_results)))
cat(sprintf("Chi-squared significant (p<0.05):  %d / %d\n",
            sum(all_results$Chi2_p < 0.05), nrow(all_results)))