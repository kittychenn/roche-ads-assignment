## Load Libraries ----------
library(pharmaverseadam)
library(gtsummary) # not able to load
library(gt) # not able to load

## Pull data ----------
adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae

## Filter data ----------
adae_final <- adae |>
  # Filter treatment emergent AEs
  filter(TRTEMFL == 'Y')

## Create table for treatment-emergent adverse events (TEAEs) ----------
tbl_teae <- tbl_hierarchical(
  adae_final,
  variables = c(AESOC, AETERM),
  by = ACTARM,
  id = USUBJID,
  denominator = adsl,
  overall_row = TRUE
) |>
  sort_hierarchical(sort = everything() ~ "descending") 

# Print table as pdf
tbl_teae |> 
  as_gt() |>
  gt::gtsave("question_3_tlg/ae_summary_table.pdf")
