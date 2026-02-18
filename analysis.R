library(dplyr)
library(ggplot2)
library(tidyr)
library(stringr)

# =============================================================================
# Load data
# =============================================================================
human <- read.csv("data/contributors_quan.csv", check.names = FALSE)
llm   <- read.csv("llm_responses_100.csv", check.names = FALSE)

# Create output directory for plots
dir.create("plots", showWarnings = FALSE)

# =============================================================================
# Define question pairs: list of (short_label, human_col, llm_col, valid_options)
# =============================================================================

# --- Likert questions (Never / Occasionally / Often / Always) ---
likert_options <- c("Never", "Occasionally", "Often", "Always")

likert_pairs <- list(
  list(
    label   = "PR containing Source Code",
    h_col   = "I.contribute.pull.requests.containing.exclusively...Source.code",
    l_col   = 'I contribute pull requests containing exclusively source code: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "PR containing Test Code",
    h_col   = "I.contribute.pull.requests.containing.exclusively...Test.code",
    l_col   = 'I contribute pull requests containing exclusively Test code: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "PR containing Documentation",
    h_col   = "I.contribute.pull.requests.containing.exclusively...Documentation",
    l_col   = 'I contribute pull requests containing exclusively Documentation: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "PR containing Source + Test",
    h_col   = "I.contribute.pull.requests.containing.exclusively...Source.code...Test.code",
    l_col   = 'I contribute pull requests containing exclusively Source Code + Test code: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "PR containing Source + Docs",
    h_col   = "I.contribute.pull.requests.containing.exclusively...Source.code...Documentation",
    l_col   = 'I contribute pull requests containing exclusively Source code + Documentation: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "PR containing Test + Docs",
    h_col   = "I.contribute.pull.requests.containing.exclusively...Test.code...Documentation",
    l_col   = 'I contribute pull requests containing exclusively Test code + Documentation: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "PR containing Source + Test + Docs",
    h_col   = "I.contribute.pull.requests.containing.exclusively...Source.Code..Test.code.and.Documentation",
    l_col   = 'I contribute pull requests containing exclusively Source code, Test code and Documentation: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "Before PR: Communicate changes",
    h_col   = "Before.starting.to.work.on.a.pull.request..I...Communicate.my.changes.to.the.project.core.team",
    l_col   = 'Before Starting to work on a pull request, I communicate my intended changes with the project core team: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "Before PR: Lookup guidelines",
    h_col   = "Before.starting.to.work.on.a.pull.request..I...Lookup.project.pull.request.guidelines",
    l_col   = 'Before Starting to work on a pull request, I Lookup project pull request guidelines: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "Before PR: Lookup open issues",
    h_col   = "Before.starting.to.work.on.a.pull.request..I...Lookup.for.open.issues.related.to.my.changes",
    l_col   = 'Before Starting to work on a pull request, I Lookup for open issues related to my intended changes: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "Before PR: Check similar PRs",
    h_col   = "Before.starting.to.work.on.a.pull.request..I...Check.whether.similar.pull.requests.were.processed.recently",
    l_col   = 'Before Starting to work on a pull request, I check whether similar pull requests were merged/rejected recently: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "Before PR: Check branches/forks",
    h_col   = "Before.starting.to.work.on.a.pull.request..I...Check.other.project.branches..or.forks..for.related.features",
    l_col   = 'Before Starting to work on a pull request, I check other project branches or forks for features related to my pull request: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "Before PR: Check discussions",
    h_col   = "Before.starting.to.work.on.a.pull.request..I...Check.project.discussions..emails.forums.IRC..for.related.topics",
    l_col   = 'Before Starting to work on a pull request, I check project discussions (emails/forums/IRC) for topics related to my pull request: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "Before PR: Assigned by leader",
    h_col   = "Before.starting.to.work.on.a.pull.request..I...Get.assigned.some.work.by.my.project.leader",
    l_col   = 'Before Starting to work on a pull request, I get some work assigned by my project leader: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "Submit PR: Format per guidelines",
    h_col   = "When.I.am.ready.to.submit.a.pull.request..I...Format.it.according.to.project.guidelines",
    l_col   = 'When I am ready to submit a pull request, I Format the pull request according to project guidelines: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "Submit PR: Run tests",
    h_col   = "When.I.am.ready.to.submit.a.pull.request..I...Run.the.tests.against.it",
    l_col   = 'When I am ready to submit a pull request, I run the tests against my pull request: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "Submit PR: Check similar PRs",
    h_col   = "When.I.am.ready.to.submit.a.pull.request..I...Check.whether.similar.pull.requests.were.processed.recently",
    l_col   = 'When I am ready to submit a pull request, I check whether similar pull requests were merged/rejected recently: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "Submit PR: Check branches/forks",
    h_col   = "When.I.am.ready.to.submit.a.pull.request..I...Check.other.project.branches..or.forks..for.features.related.to.my.pull.request",
    l_col   = 'When I am ready to submit a pull request, I check other project branches (or forks) for features related to my pull request: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  ),
  list(
    label   = "Submit PR: Check discussions",
    h_col   = "When.I.am.ready.to.submit.a.pull.request..I...Check.project.discussions.for.topics.related.to.it",
    l_col   = 'When I am ready to submit a pull request, I  check project discussions (emails/forums/IRC) for topics related to my pull request: Answer with only one of the following: (Never, Occasionally, Often, Always)',
    options = likert_options
  )
)

# --- Factor questions (Negatively / Does not affect me / Positively) ---
factor_options <- c("Negatively", "Does not affect me", "Positively")

factor_pairs <- list(
  list(
    label   = "Factor: Project roadmap",
    h_col   = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Existence.of.project.roadmap",
    l_col   = 'How does the following factor affect your decision to contribute to a project: Existence of project roadmap. Answer with only one of the following: (Negatively, Does not affect me, positively)',
    options = factor_options
  ),
  list(
    label   = "Factor: Contributor guidelines",
    h_col   = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Existence.of.contributor.guidelines",
    l_col   = 'How does the following factor affect your decision to contribute to a project: Existence of contributor guidelines. Answer with only one of the following: (Negatively, Does not affect me, positively)',
    options = factor_options
  ),
  list(
    label   = "Factor: Issue tracking system",
    h_col   = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Existence.of.issue.tracking.system",
    l_col   = 'How does the following factor affect your decision to contribute to a project: Existence of issue tracking system (Github or other). Answer with only one of the following: (Negatively, Does not affect me, positively)',
    options = factor_options
  ),
  list(
    label   = "Factor: Code review process",
    h_col   = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Existence.of.code.review.process",
    l_col   = 'How does the following factor affect your decision to contribute to a project: Existence of code review process. Answer with only one of the following: (Negatively, Does not affect me, positively)',
    options = factor_options
  ),
  list(
    label   = "Factor: Many open PRs",
    h_col   = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Large.numbers.of.already.open.pull.requests",
    l_col   = 'How does the following factor affect your decision to contribute to a project: large numbers of already open pull requests. Answer with only one of the following: (Negatively, Does not affect me, positively)',
    options = factor_options
  ),
  list(
    label   = "Factor: Project is famous",
    h_col   = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Project.is.famous",
    l_col   = 'How does the following factor affect your decision to contribute to a project: Project is famous (large number of forkes/stars). Answer with only one of the following: (Negatively, Does not affect me, positively)',
    options = factor_options
  ),
  list(
    label   = "Factor: Project is active",
    h_col   = "X.From.hereon..questions.are.not.project.specific..How.do.the.following.factors.affect.your.decision.to.contribute.to.a.project....Project.is.very.active",
    l_col   = 'How does the following factor affect your decision to contribute to a project: Project is very active (pushes, pull requests, issues are being processed daily). Answer with only one of the following: (Negatively, Does not affect me, positively)',
    options = factor_options
  )
)

# --- Guidelines lookup question ---
guidelines_pair <- list(
  label   = "Looked up PR guidelines",
  h_col   = "Did.you.look.up.for.the.project.s.pull.request.guidelines.at.least.once.",
  l_col   = "Did you look up for the project's pull request guidelines at least once? Answer with only one of the following: (Yes and I did find sufficient guidelines, Yes and I did find guidelines but they were insufficient, yes but there were no guidelines, No)",
  options = c("Yes, and I did find sufficient guidelines",
              "Yes, and I did find guidelines but they were insufficient",
              "Yes, but there were no guidelines",
              "No")
)

# Combine all pairs
all_pairs <- c(likert_pairs, factor_pairs, list(guidelines_pair))

# =============================================================================
# Helper: Standardise answer text (fix case mismatches)
# =============================================================================
standardise_answer <- function(x, valid_options) {
  x <- str_trim(x)
  # Case-insensitive match to valid options
  matched <- valid_options[match(tolower(x), tolower(valid_options))]
  # If no match, keep original (will show up as its own bar — easy to spot)
  ifelse(is.na(matched), x, matched)
}

# =============================================================================
# Generate a side-by-side bar chart for one question pair
# =============================================================================
plot_comparison <- function(pair, human_df, llm_df) {
  label   <- pair$label
  h_col   <- pair$h_col
  l_col   <- pair$l_col
  options <- pair$options

  # Extract and clean human answers
  h_answers <- human_df[[h_col]]
  h_answers <- h_answers[!is.na(h_answers) & h_answers != ""]
  h_answers <- standardise_answer(h_answers, options)

  # Extract and clean LLM answers
  l_answers <- llm_df[[l_col]]
  l_answers <- l_answers[!is.na(l_answers) & l_answers != ""]
  l_answers <- standardise_answer(l_answers, options)

  # Build proportion tables
  h_tbl <- as.data.frame(table(factor(h_answers, levels = options)))
  h_tbl$pct    <- h_tbl$Freq / sum(h_tbl$Freq) * 100
  h_tbl$source <- "Human"

  l_tbl <- as.data.frame(table(factor(l_answers, levels = options)))
  l_tbl$pct    <- l_tbl$Freq / sum(l_tbl$Freq) * 100
  l_tbl$source <- "LLM"

  plot_data <- rbind(h_tbl, l_tbl)
  names(plot_data)[1] <- "Answer"

  # Plot
  p <- ggplot(plot_data, aes(x = Answer, y = pct, fill = source)) +
    geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
    geom_text(aes(label = paste0(round(pct, 1), "%")),
              position = position_dodge(width = 0.8), vjust = -0.5, size = 3) +
    scale_fill_manual(values = c("Human" = "#4C72B0", "LLM" = "#DD8452")) +
    labs(
      title = label,
      subtitle = paste0("Human (n=", sum(h_tbl$Freq), ") vs LLM (n=", sum(l_tbl$Freq), ")"),
      x = "", y = "Percentage (%)", fill = "Source"
    ) +
    theme_minimal() +
    theme(
      axis.text.x  = element_text(angle = 30, hjust = 1, size = 9),
      plot.title    = element_text(face = "bold", size = 13),
      plot.subtitle = element_text(size = 10, color = "grey40"),
      legend.position = "top"
    ) +
    ylim(0, max(plot_data$pct) * 1.15)

  return(p)
}

# =============================================================================
# Generate and save all plots
# =============================================================================
for (i in seq_along(all_pairs)) {
  pair <- all_pairs[[i]]
  cat("Plotting:", pair$label, "\n")

  p <- plot_comparison(pair, human, llm)

  # Clean filename
  fname <- gsub("[^A-Za-z0-9_]", "_", pair$label)
  fname <- gsub("_+", "_", fname)
  ggsave(
    filename = paste0("plots/", sprintf("%02d", i), "_", fname, ".png"),
    plot = p, width = 8, height = 5, dpi = 150
  )
}

# =============================================================================
# Special case: "How do you contribute code" (4 checkbox cols vs 1 text col)
# =============================================================================
cat("Plotting: How do you contribute code (checkbox comparison)\n")

# Human: 4 checkbox columns → count how many selected each option
contribute_cols <- c(
  "How.do.you.contribute.code.to.the.project....I.have.commit.access.and.commit..to.the.main.branch",
  "How.do.you.contribute.code.to.the.project....I.have.commit.access.and.commit.to.other.branches",
  "How.do.you.contribute.code.to.the.project....I.have.commit.access.and.contribute.through.branch.to.branch.pull.requests",
  "How.do.you.contribute.code.to.the.project....I.only.contribute.to.the.project.through.pull.requests"
)

contribute_labels <- c("Commit to main", "Commit to other branches",
                        "Branch-to-branch PRs", "Only through PRs")

h_contribute <- data.frame(
  Answer = contribute_labels,
  count  = sapply(contribute_cols, function(col) sum(!is.na(human[[col]]) & human[[col]] != "")),
  stringsAsFactors = FALSE
)
h_contribute$pct    <- h_contribute$count / nrow(human) * 100
h_contribute$source <- "Human"

# LLM: 1 comma-separated text column → check which options appear in each response
llm_contribute_col <- 'How do you contribute code to the project? Select all that apply: (I have commit access and commit  to the main branch, I have commit access and commit to other branches, I have commit access and contribute through branch-to-branch pull requests, I only contribute to the project through pull requests)'

llm_answers <- llm_df <- llm[[llm_contribute_col]]
llm_answers <- tolower(llm_answers)

l_contribute <- data.frame(
  Answer = contribute_labels,
  count  = c(
    sum(str_detect(llm_answers, "commit.*main branch")),
    sum(str_detect(llm_answers, "commit to other branches")),
    sum(str_detect(llm_answers, "branch-to-branch|branch.to.branch")),
    sum(str_detect(llm_answers, "only contribute.*through pull requests"))
  ),
  stringsAsFactors = FALSE
)
l_contribute$pct    <- l_contribute$count / nrow(llm) * 100
l_contribute$source <- "LLM"

contribute_data <- rbind(h_contribute, l_contribute)

p_contribute <- ggplot(contribute_data, aes(x = Answer, y = pct, fill = source)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), "%")),
            position = position_dodge(width = 0.8), vjust = -0.5, size = 3) +
  scale_fill_manual(values = c("Human" = "#4C72B0", "LLM" = "#DD8452")) +
  labs(
    title = "How do you contribute code to the project?",
    subtitle = paste0("Human (n=", nrow(human), ") vs LLM (n=", nrow(llm), ") — select all that apply"),
    x = "", y = "Percentage (%)", fill = "Source"
  ) +
  theme_minimal() +
  theme(
    axis.text.x  = element_text(angle = 30, hjust = 1, size = 9),
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10, color = "grey40"),
    legend.position = "top"
  ) +
  ylim(0, max(contribute_data$pct) * 1.15)

ggsave("plots/00_How_contribute_code.png", plot = p_contribute, width = 9, height = 5, dpi = 150)

cat("\nAll plots saved to plots/ folder!\n")