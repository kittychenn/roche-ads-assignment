## Load libraries for log file ----------
library(here)
library(logr)

# Create temp file location
log_file <- file.path(here(), "question_1_sdtm/01_create_ds_domain.log")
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
data_ds_raw <- pharmaverseraw::ds_raw
dm <- pharmaversesdtm::dm # dm domain data to get the reference start date

## Pull controlled terminology (CT) data ----------
sdtm_ct <- read.csv('question_1_sdtm/sdtm_ct.csv')

cat("Step 1: Derive DSCAT variable and create oak ID \n")
## Create oak ID for variable mapping ----------
data_ds_oak <- data_ds_raw |>
  # Create temp variable for  DCSAT from IT.DSDECOD and OTHERSP 
  # (if there is missing IT.DSDECOD) for direct mapping
  mutate(
    DSCAT_fill = case_when(
      IT.DSDECOD == "Randomized" &
        is.na(OTHERSP) ~ "PROTOCOL MILESTONE",
      !is.na(OTHERSP) ~ "OTHER EVENT",
      TRUE ~ "DISPOSITION EVENT"
    )
  ) |>
  generate_oak_id_vars(pat_var = "PATNUM", raw_src = "raw_ds")

cat("Step 2: Map columns \n")
## Map topic variable ----------
## No controlled terminology variables (IT.DSTERM, OTHERSP)
## Controlled terminology variables

# Map IT.DSTERM
data_ds_map <- assign_no_ct(raw_dat = data_ds_oak,
                            raw_var = "IT.DSTERM",
                            tgt_var = "DSTERM") |>
  
  ## Map remaining variables ----------
# If IT.DSTERM has missing values then fill with OTHERSP
assign_no_ct(raw_dat = data_ds_oak,
             raw_var = "OTHERSP",
             tgt_var = "DSTERM") |>
  # Map DSSTDTC with date in ISO format
  assign_datetime(
    raw_dat = data_ds_oak,
    raw_var = "IT.DSSTDAT",
    tgt_var = "DSSTDTC",
    raw_fmt = "m-d-y"
  ) |>
  # Map DSDTC (datetime) from date + time
  assign_datetime(
    raw_dat = data_ds_oak,
    raw_var = c("DSDTCOL", "DSTMCOL"),
    tgt_var = "DSDTC",
    raw_fmt = c("m-d-y", "H:M")
  ) |>
  # Map INSTANCE to VISIT
  assign_no_ct(raw_dat = data_ds_oak,
               raw_var = "INSTANCE",
               tgt_var = "VISIT") |>
  # Map VISITNUM
  assign_ct(
    raw_dat = data_ds_oak,
    raw_var = 'INSTANCE',
    tgt_var = 'VISITNUM',
    ct_spec = sdtm_ct,
    ct_clst = 'VISITNUM'
  ) |>
  # Map DSDECOD
  assign_ct(
    raw_dat = data_ds_oak,
    raw_var = 'IT.DSDECOD',
    tgt_var = 'DSDECOD',
    ct_spec = sdtm_ct,
    ct_clst = 'C66727'
  ) |>
  # Fill missing DSDECOD with OTHERSP
  assign_no_ct(raw_dat = data_ds_oak,
               raw_var = 'OTHERSP',
               tgt_var = 'DSDECOD') |>
  # Map DSCAT
  assign_ct(
    raw_dat = data_ds_oak,
    raw_var = "DSCAT_fill",
    tgt_var = "DSCAT",
    ct_spec = sdtm_ct,
    ct_clst = "C74558"
  )


## Add remaining SDTM variables  ----------
data_ds_final <- data_ds_map |>
  mutate(
    STUDYID = data_ds_raw$STUDY,
    DOMAIN = 'DS',
    # Study number is 01
    USUBJID = paste0("01-", data_ds_raw$PATNUM),
    DSDECOD = toupper(DSDECOD),
    # If VISITNUM is missing integer then flag as NA
    VISITNUM = case_when(str_detect(VISITNUM, "^[0-9]+$") ~ VISITNUM, TRUE ~ NA)
  ) |>
  # Deriving DSSEQ based on order of subject and disposition dates
  derive_seq(tgt_var = "DSSEQ",
             rec_vars = c("USUBJID", "DSSTDTC", 'DSDTC')) |>
  # Deriving study date
  derive_study_day(
    dm_domain = dm,
    tgdt = "DSSTDTC",
    refdt = "RFXSTDTC",
    study_day_var = "DSSTDY"
  ) |>
  select(
    STUDYID,
    DOMAIN,
    USUBJID,
    DSSEQ,
    DSTERM,
    DSDECOD,
    DSCAT,
    VISITNUM,
    VISIT,
    DSDTC,
    DSSTDTC,
    DSSTDY
  )


cat("Step 3: Data quality check \n")
## Data quality checks  ----------
test_that("DS domain data quality", {
  ## ---- Object & structure ----
  # Expect required variables in final data
  vars_req <- c(
    "STUDYID",
    "DOMAIN",
    "USUBJID",
    "DSSEQ",
    "DSTERM",
    "DSDECOD",
    "DSCAT",
    "VISITNUM",
    "VISIT",
    "DSDTC",
    "DSSTDTC",
    "DSSTDY"
  )
  
  expect_true(all(vars_req %in% names(data_ds_final)))
  
  ## ---- Expected row count ----
  # Expect same number of rows as raw input
  expect_equal(nrow(data_ds_final), nrow(data_ds_raw))
  
  ## ---- Key identifiers ----
  # Expect value for USUBJID
  expect_false(anyNA(data_ds_final$USUBJID))
  
  # Exoect DSSEQ to be non-missing and unique within subject
  expect_false(anyNA(data_ds_final$DSSEQ))
  expect_true(all(
    ave(
      data_ds_final$DSSEQ,
      data_ds_final$USUBJID,
      FUN = function(x)
        length(x) == length(unique(x))
    )
  ))
  
  ## ---- Controlled terminology & text ----
  # Expect no missingness in DSTERM, DSCAT, and DSDECOD since filled with OTHERSP
  expect_false(anyNA(data_ds_final$DSTERM))
  expect_false(anyNA(data_ds_final$DSDECOD))
  expect_true(all(data_ds_final$DSDECOD == toupper(data_ds_final$DSDECOD)))
  
  expect_false(anyNA(data_ds_final$DSCAT))
  
  ## ---- Date / datetime checks ----
  # Expect ISO 8601 format
  expect_true(all(
    is.na(data_ds_final$DSSTDTC) |
      grepl("^\\d{4}-\\d{2}-\\d{2}", data_ds_final$DSSTDTC)
  ))
  
  expect_true(all(
    is.na(data_ds_final$DSDTC) |
      grepl("^\\d{4}-\\d{2}-\\d{2}", data_ds_final$DSDTC)
  ))
  
  ## ---- Study day derivation ----
  # DSSTDY should be integer when present
  expect_true(all(is.na(data_ds_final$DSSTDY) |
                    (data_ds_final$DSSTDY %% 1 == 0)))
})

# Save data
write.csv(data_ds_final, "question_1_sdtm/ds.csv")

# Close the external connection for log file
cat("=============================================\n")
cat("Analysis ended:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("=============================================\n\n")

sink(type = "message")
sink()
close(con)
