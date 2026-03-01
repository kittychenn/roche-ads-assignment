## Load libraries for log file ----------
library(here)
library(logr)

# Create temp file location
log_file <- file.path(here(), "question_3_tlg/02_create_visualizations.log")
con <- file(log_file, open = "wt", encoding = "UTF-8")
sink(con, split = TRUE)
sink(type = "message")

cat("=============================================\n")
cat("Analysis started:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("R version:", R.version.string, "\n")
cat("=============================================\n\n")

## Load libraries ----------
library(pharmaverseadam)
library(ggplot2)
library(dplyr)
library(scales)
library(stats)

## Pull data ----------
adae <- pharmaverseadam::adae

cat("Step 1: Creating visualizations - AE severity distribution\n")
## AE severity distribution by treatment bar chart ----------
plot_ae_severity <- ggplot(adae, aes(x = ACTARM, fill = AESEV)) +
  geom_bar() +
  labs(title = 'AE severity distribution by treatment',
       x = 'Treatment Arm',
       y = 'Count of AEs')

# Print plot as png
ggsave("question_3_tlg/plot_ae_severity.png", plot = plot_ae_severity, width = 8, height = 6, dpi = 300)
  
cat("Step 2: Creating visualizations - Top 10 AE\n")
## Top 10 frequent AE plot ----------
# Summarize events and derive incidence rates
ae_summary <- adae |>
  # To see the total number of subjects, remove any duplicate subject IDs
  group_by(USUBJID) |>
  distinct(AETERM) |>
  ungroup() |>
  group_by(AETERM) |>
  # Summarize total number of participants by AE
  summarise(
    n = n(),
    .groups = "drop"
  ) |>
  # Pull total number of unique subject ID
  # Calculate incidence by participants with AD by total number of participants
  mutate(
    N_total = n_distinct(adae$USUBJID),
    incidence = n / N_total
  ) |>
  # Calculate 95% Clopper-Pearson CI (exact) using binom.test and pull upper/lower limits
  rowwise() |>
  mutate(
    bt = list(binom.test(n, N_total)),
    lower = bt$conf.int[1],
    upper = bt$conf.int[2]
  ) |>
  ungroup() |>
  select(-bt) |>
  # Reorder to get top 10 most frequent
  slice_max(order_by = n, n = 10) |>
  arrange(desc(n))

# Plot
plot_top_ae <- ggplot(ae_summary, aes(x = incidence, y = reorder(AETERM, incidence))) +
  geom_point(size = 3, color = "BLACK") +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.2, color = "black") +
  scale_x_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title = "Top 10 Most Frequent Adverse Events",
    subtitle = paste0("n = ", n_distinct(adae$USUBJID), " subjects; 95% Clopper-Pearson CIs"),
    x = "Percentage of Patients (%)",
    y = NULL
  ) 

# Print plot as png
ggsave("question_3_tlg/plot_top_ae.png", plot = plot_top_ae, width = 8, height = 6, dpi = 300)

# Close the external connection for log file
cat("=============================================\n")
cat("Analysis ended:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("=============================================\n\n")

sink(type = "message")
sink()
close(con)
