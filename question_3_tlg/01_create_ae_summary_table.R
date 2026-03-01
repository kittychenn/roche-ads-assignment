## Load libraries for log file ----------
library(here)
library(logr)

# Create temp file location
log_file <- file.path(here(), "question_3_tlg/01_create_ae_summary_table.log")
con <- file(log_file, open = "wt", encoding = "UTF-8")
sink(con, split = TRUE)
sink(type = "message")

cat("=============================================\n")
cat("Analysis started:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("R version:", R.version.string, "\n")
cat("=============================================\n\n")

## Load libraries ----------
library(pharmaverseadam)
library(gtsummary) 
library(gt) 
library(tidyverse)
library(webshot2)

## Pull data ----------
adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae

cat("Step 1: Filter data for treatment emergent AEs \n")
## Filter data ----------
adae_final <- adae |>
  filter(
    # Filter for safety population
    SAFFL == "Y",
    # Filter for treatment emergent AEs
    TRTEMFL == 'Y')

cat("Step 1: Create table for treatment emergent AEs \n")
## Create table for treatment-emergent adverse events (TEAEs) ----------
tbl_teae <- tbl_hierarchical(
  adae_final,
  variables = c(AESOC, AETERM),
  by = ACTARM,
  id = USUBJID,
  denominator = adsl,
  overall_row = TRUE,
  label = "..ard_hierarchical_overall.." ~ "Treatment Emergent AEs"
) |>
  sort_hierarchical(sort = everything() ~ "descending") 

# Print table as pdf
tbl_teae |> 
  as_gt() |>
  gt::gtsave("question_3_tlg/ae_summary_table.pdf")

# Close the external connection for log file
cat("=============================================\n")
cat("Analysis ended:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("=============================================\n\n")

sink(type = "message")
sink()
close(con)
