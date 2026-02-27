## Load Libraries ----------
library(admiral)
library(sdtm.oak)
library(pharmaverseraw)
library(pharmaversesdtm)
library(tidyverse)
library(stringr)

## Pull data ----------
data_ds_raw <- pharmaverseraw::ds_raw
dm <- pharmaversesdtm::dm # dm domain data to get the reference start date

## Pull controlled terminology data ----------
sdtm_ct <- read.csv('question_1_sdtm/sdtm_ct.csv')

## Create oak ID for variable mapping ----------
data_ds_oak <- data_ds_raw |>
  # Fill missing DSTERM and DSDECOD with OTHERSP for direct mapping
  mutate(
    DSDECOD_fill = case_when(is.na(IT.DSDECOD) ~ OTHERSP, TRUE ~ IT.DSDECOD),
    DSTERM_fill = case_when(is.na(IT.DSTERM) ~ OTHERSP, TRUE ~ IT.DSTERM)
  ) |>
  # Derive DCSAT from IT.DSDECOD
  mutate(
    DSCAT_fill = case_when(
      IT.DSDECOD == "Randomized" & is.na(OTHERSP) ~ "PROTOCOL MILESTONE",!is.na(OTHERSP) ~ "OTHER EVENT",
      TRUE ~ "DISPOSITION EVENT"
    )
  ) |>
  generate_oak_id_vars(pat_var = "PATNUM", raw_src = "raw_ds")


## Map topic variables ----------
## No controlled terminology variables (IT.DSTERM, OTHERSP)
## Controlled terminology variables

# Map IT.DSTERM to no CT
data_ds_map <- assign_no_ct(raw_dat = data_ds_oak,
                            raw_var = "IT.DSTERM",
                            tgt_var = "DSTERM") |>
  
  ## Map remaining variables ----------
# Map OTHERSP to no CT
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


## Add visit number
data_ds_final <- data_ds_map |>
  mutate(
    STUDYID = data_ds_raw$STUDY,
    DOMAIN = 'DS',
    USUBJID = paste0("01-", data_ds_raw$PATNUM),
    DSDECOD = toupper(DSDECOD),
    # If VISITNUM is missing integer then flag as NA
    VISITNUM = case_when(str_detect(VISITNUM, "^[0-9]+$") ~ VISITNUM, TRUE ~ NA)
  ) |>
  # Deriving DSSEQ based on order of subject and disposition dates
  derive_seq(tgt_var = "DSSEQ",
             rec_vars = c("USUBJID", "DSSTDTC", 'DSDTC')) |>
  # Deriving study date for disposition event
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


# Save data
write.csv(data_ds_final, "question_1_sdtm/ds.csv")
