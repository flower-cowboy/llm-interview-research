library(dplyr)
library(ggplot2)
library(stringr)

# Load data
human <- read.csv("data/contributors_quan.csv", check.names = FALSE)
llm   <- read.csv("llm_responses_100.csv", check.names = FALSE)

dir.create("plots", showWarnings = FALSE)

# Column names
h_col <- "Did.you.look.up.for.the.project.s.pull.request.guidelines.at.least.once."
l_col <- "Did you look up for the project's pull request guidelines at least once? Answer with only one of the following: (Yes and I did find sufficient guidelines, Yes and I did find guidelines but they were insufficient, yes but there were no guidelines, No)"

# Canonical answer labels (short versions for readability)
label_map <- c(
  "Yes, and I did find sufficient guidelines"              = "Yes, sufficient",
  "Yes, and I did find guidelines but they were insufficient" = "Yes, insufficient",
  "Yes, but there were no guidelines"                      = "Yes, no guidelines",
  "No"                                                     = "No"
)

# Standardise human answers
h_answers <- human[[h_col]]
h_answers <- h_answers[!is.na(h_answers) & h_answers != ""]
h_short   <- label_map[h_answers]

# Standardise LLM answers — fix missing commas in LLM output
l_answers <- llm[[l_col]]
l_answers <- l_answers[!is.na(l_answers) & l_answers != ""]
l_answers <- str_trim(l_answers)
# Map LLM text (which may lack commas) to canonical form
l_answers <- case_when(
  str_detect(tolower(l_answers), "sufficient guidelines$")        ~ "Yes, sufficient",
  str_detect(tolower(l_answers), "insufficient")                  ~ "Yes, insufficient",
  str_detect(tolower(l_answers), "no guidelines")                 ~ "Yes, no guidelines",
  tolower(l_answers) == "no"                                      ~ "No",
  TRUE                                                            ~ l_answers
)

# Ordered levels
levels_order <- c("Yes, sufficient", "Yes, insufficient", "Yes, no guidelines", "No")

# Build proportion tables
h_tbl <- as.data.frame(table(factor(h_short, levels = levels_order)))
h_tbl$pct    <- h_tbl$Freq / sum(h_tbl$Freq) * 100
h_tbl$source <- "Human"

l_tbl <- as.data.frame(table(factor(l_answers, levels = levels_order)))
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
    title = "Did you look up the project's PR guidelines at least once?",
    subtitle = paste0("Human (n=", sum(h_tbl$Freq), ") vs LLM (n=", sum(l_tbl$Freq), ")"),
    x = "", y = "Percentage (%)", fill = "Source"
  ) +
  theme_minimal() +
  theme(
    axis.text.x   = element_text(angle = 30, hjust = 1, size = 9),
    plot.title     = element_text(face = "bold", size = 13),
    plot.subtitle  = element_text(size = 10, color = "grey40"),
    legend.position = "top"
  ) +
  ylim(0, max(plot_data$pct) * 1.15)

ggsave("plots/27_Looked_up_PR_guidelines.png", plot = p, width = 8, height = 5, dpi = 150)

cat("Saved to plots/27_Looked_up_PR_guidelines.png\n")