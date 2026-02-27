## Load Libraries ----------
library(pharmaverseadam)
library(ggplot2)
library(dplyr)
library(scales)

## Pull data ----------
adae <- pharmaverseadam::adae

## AE severity distribution by treatment bar chart ----------
plot_ae_severity <- ggplot(adae, aes(x = ACTARM, fill = AESEV)) +
  geom_bar() +
  labs(title = 'AE severity distribution by treatment',
       x = 'Treatment Arm',
       y = 'Count of AEs')

# Print plot as png
ggsave("question_3_tlg/plot_ae_severity.png", plot = plot_ae_severity)
  
## Top 10 frequent AE plot ----------
# Summarize events and derive incidence rates
# Count events and calculate incidence rates
ae_summary <- adae |>
  group_by(AETERM) |>
  summarise(
    # Number of subjects with AE
    n = n(),
    .groups = "drop"
  ) |>
  mutate(
    N_total = n_distinct(adae$USUBJID),
    incidence = n / N_total
  ) |>
  # 95% CI for proportion using binomial approximation
  mutate(
    se = sqrt(incidence * (1 - incidence) / N_total),
    lower = incidence - 1.96 * se,
    upper = incidence + 1.96 * se
  ) |>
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
ggsave("question_3_tlg/plot_top_ae.png", plot = plot_top_ae)
