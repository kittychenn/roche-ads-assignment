## Load libraries ----------
library(pharmaverseadam)
library(gtsummary) 
library(gt) 
library(tidyverse)
library(webshot2)

## Pull data ----------
adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae

## Filter data ----------
adae_final <- adae |>
  filter(
    # Filter for safety population
    SAFFL == "Y",
    # Filter for treatment emergent AEs
    TRTEMFL == 'Y')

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
