## Load libraries for log file ----------
library(here)
library(logr)

# Create temp file location
log_file <- file.path(here(), "question_2_adam/create_adsl.log")
con <- file(log_file, open = "wt", encoding = "UTF-8")
sink(con, split = TRUE)
sink(type = "message")

cat("=============================================\n")
cat("Analysis started:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("R version:", R.version.string, "\n")
cat("=============================================\n\n")

## Load libraries ----------
library(admiral)
library(sdtm.oak)
library(pharmaverseraw)
library(pharmaversesdtm)
library(tidyverse)
library(stringr)

## Pull data ----------
dm <- pharmaversesdtm::dm
vs <- pharmaversesdtm::vs
ex <- pharmaversesdtm::ex
ds <- pharmaversesdtm::ds 
ae <- pharmaversesdtm::ae


# Convert blanks to NA ----------
dm <- convert_blanks_to_na(dm)
ds <- convert_blanks_to_na(ds)
ex <- convert_blanks_to_na(ex)
ae <- convert_blanks_to_na(ae)
vs <- convert_blanks_to_na(vs)

cat("Step 1: Convert ADSL from SDTM to ADaM \n")
## Create ADSL from SDTM to ADaM ----------
# Remove domain since not in ADaM
adsl <- dm |> select(-DOMAIN)

cat("Step 2: Derive variables \n")
#### Derive age categories ----------
adsl_cat <- adsl |>
  mutate(AGEGR9N = case_when(
    AGE < 18 ~ 1,
    AGE %in% 18:50 ~ 2,
    AGE > 50 ~ 3,
    TRUE ~ NA
  ),
  AGEGR9 = factor(AGEGR9N, levels = 1:3, labels = c('<18', '18 - 50', '>50')))

#### Derive exposure ----------
ex_ext <- ex |>
  derive_vars_dtm(
    dtc = EXSTDTC,
    new_vars_prefix = 'EXST'
  ) |>
  derive_vars_dtm(
    dtc = EXENDTC,
    new_vars_prefix = "EXEN",
    time_imputation = "last"
  )

#### Derive treatment start date, treatment end date, imputation flag, and randomization flag  ----------
adsl_der <- adsl_cat |>
  # Treatment Start Datetime
  derive_vars_merged(
    dataset_add = ex_ext,
    # Filter for valid dose as per NOTE
    filter_add = EXDOSE > 0 | (EXDOSE == 0 & str_detect(toupper(EXTRT), "PLACEBO")),
    # Group by ID
    by_vars = exprs(STUDYID, USUBJID),
    # Create date + time variable and imputation flag
    new_vars = exprs(TRTSDTM = EXSTDTM, TRTSTMF = EXSTTMF),
    order = exprs(EXSTDTM, EXSEQ),
    mode = "first"
  ) |>
  # Treatment End Datetime - needed for LSTAVLDT
  derive_vars_merged(
    dataset_add = ex_ext,
    # Filter for valid dose as per NOTE
    filter_add = EXDOSE > 0 | (EXDOSE == 0 & str_detect(toupper(EXTRT), "PLACEBO")),
    # Group by ID
    by_vars = exprs(STUDYID, USUBJID),
    # Create date + time variable and imputation flag
    new_vars = exprs(TRTEDTM = EXENDTM, TRTETMF = EXENTMF),
    order = exprs(EXENDTM, EXSEQ),
    mode = "last"
  ) |> 
  # Randomization flag - if missing ARM then no randomization; otherwise yes
  derive_var_merged_exist_flag(
    dataset_add = dm,
    by_vars = exprs(STUDYID, USUBJID),
    new_var = ITTFL,
    missing_value = 'N',
    condition = !is.na(ARM)
  ) 

#### Derive last known alive date ----------
adsl_final <- adsl_der |> 
  derive_vars_extreme_event(
    by_vars = exprs(STUDYID, USUBJID),
    # Examine across vital signs visit dates
    events = list(
      event(
        dataset_name = 'vs',
        order = exprs(VSDTC, VSSEQ),
        # Check for non missing values in start date and results
        condition = (!is.na(VSDTC) & (!is.na(VSSTRESN) & !is.na(VSSTRESC))),
        set_values_to = exprs(
          # If condition met, use start date as last known date
          LSTAVLDT = convert_dtc_to_dt(VSDTC),
          seq = VSSEQ
        )
      ),
      # Examine across adverse event visit dates
      event(
        dataset_name = 'ae',
        order = exprs(AESTDTC, AESEQ),
        # Check for non missing values in start date
        condition = !is.na(AESTDTC),
        set_values_to = exprs(
          # If condition met, use start date as last known date
          LSTAVLDT = convert_dtc_to_dt(AESTDTC),
          seq = AESEQ
        )
      ),
      # Examine across disposition event
      event(
        dataset_name = 'ds',
        order = exprs(DSSTDTC, DSSEQ),
        # Check for non missing values in start date
        condition = !is.na(DSSTDTC),
        # If condition met, use start date as last known date
        set_values_to = exprs(
          LSTAVLDT = convert_dtc_to_dt(DSSTDTC),
          seq = DSSEQ
        )
      ),
      event(
        # Examine across subject level analysis - use adsl dataset with treatment variables
        dataset_name = "adsl_der",
        # Check for non missing values in last exposure to treatment
        condition = !is.na(TRTEDTM),
        set_values_to = exprs(
          # If condition met, use this date as last known date
          LSTAVLDT = TRTEDTM,
          seq = 0
        )
      )
    ),
    source_datasets = list(vs = vs, ae = ae, ds = ds, adsl_der = adsl_der),
    tmp_event_nr_var = event_nr,
    order = exprs(LSTAVLDT, seq, event_nr),
    # Take the max date from the source datasets
    mode = "last",
    new_vars = exprs(LSTAVLDT)
  )

cat("Step 3: Data quality check \n")
test_that("ADSL data quality", {
  ## ---- Object & structure ----
  # Expect required variables in final data
  vars_req <- c(
    "AGEGR9", "AGEGR9N", "TRTSDTM", "TRTSTMF",
    "TRTEDTM", "TRTETMF", "ITTFL", "LSTAVLDT"
  )
  
  expect_true(all(vars_req %in% names(adsl_final)))
  
  ## ---- Expected row count ----
  # Expect same number of rows as raw input
  expect_equal(nrow(adsl_final), nrow(adsl))

  
  ## ---- Treatment date ordering ----
  expect_true(
    all(
      is.na(adsl_final$TRTSDTM) |
        is.na(adsl_final$TRTEDTM) |
        adsl_final$TRTSDTM <= adsl_final$TRTEDTM
    )
  )
  
  ## ---- Population flag validity ----
  expect_false(anyNA(adsl_final$ITTFL))
  expect_true(all(adsl_final$ITTFL %in% c("Y", "N")))
  
})

#### Save ADSL  ----------
write.csv(adsl_final, "question_2_adam/adsl.csv", row.names = FALSE)


# Close the external connection for log file
cat("=============================================\n")
cat("Analysis ended:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("=============================================\n\n")

sink(type = "message")
sink()
close(con)