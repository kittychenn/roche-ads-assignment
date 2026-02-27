## Load Libraries ----------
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

## Create ADSL from SDTM to ADaM ----------
# Remove domain since not in ADaM
adsl <- dm |> select(-DOMAIN)


#### Derive AGEGR9 / AGEGR9N ----------
agegr9.lookup <- exprs(
  ~condition,              ~AGEGR9,  ~AGEGR9N,
  is.na(AGE),              "Missing",        4,
  AGE < 18,                "<18",            1,
  between(AGE, 18, 50),    "18-50",           2,
  AGE > 50,                ">50",             3
)

adsl <- derive_vars_cat(
  dataset = adsl,
  definition = agegr9.lookup
)

#### Derive ITTFL ----------
adsl <- adsl |>
  mutate(
    ITTFL = if_else(ARM == "Screen Failure", "N", "Y")
  )

#### Prepare valid EX records ----------
ex.valid <- ex |>
  filter(
    EXDOSE > 0 |
      (EXDOSE == 0 & str_detect(toupper(EXTRT), "PLACEBO"))
  ) |>
  derive_vars_dtm(
    new_vars_prefix = "TRT",
    dtc = EXSTDTC,
    highest_imputation = "h",
    time_imputation = "first",
    flag_imputation = "time",
    ignore_seconds_flag = TRUE
  ) |>
  filter(!is.na(TRTDTM))

#### Derive TRTSDTM / TRTSTMF / TRTEDTM ----------
adsl <- adsl |>
  derive_vars_merged(
    dataset_add = ex.valid,
    by_vars = exprs(STUDYID, USUBJID),
    new_vars = exprs(
      TRTSDTM = TRTDTM,
      TRTSTMF = TRTTMF
    ),
    order = exprs(TRTDTM, EXSEQ),
    mode = "first"
  ) |>
  derive_vars_merged(
    dataset_add = ex.valid,
    by_vars = exprs(STUDYID, USUBJID),
    new_vars = exprs(TRTEDTM = TRTDTM),
    order = exprs(TRTDTM, EXSEQ),
    mode = "last"
  ) |>
  mutate(TRTEDT = as.Date(TRTEDTM))

#### Derive candidate dates for LSTAVLDT ----------
vs_dt <- vs |>
  filter(!(is.na(VSSTRESN) & is.na(VSSTRESC))) |>
  derive_vars_dt(
    dtc = VSDTC,
    new_vars_prefix = "VS",
    highest_imputation = "D",
    flag_imputation = "none"
  ) |>
  filter(!is.na(VSDT))

ae_dt <- ae |>
  derive_vars_dt(
    dtc = AESTDTC,
    new_vars_prefix = "AE",
    highest_imputation = "D",
    flag_imputation = "none"
  ) |>
  filter(!is.na(AEDT))

ds_dt <- ds |>
  derive_vars_dt(
    dtc = DSSTDTC,
    new_vars_prefix = "DS",
    highest_imputation = "D",
    flag_imputation = "none"
  ) |>
  filter(!is.na(DSDT))

#### Merge last observed dates ----------
adsl <- adsl |>
  derive_vars_merged(
    dataset_add = vs_dt,
    by_vars = exprs(STUDYID, USUBJID),
    new_vars = exprs(last_VSDT = VSDT),
    order = exprs(VSDT, VSSEQ),
    mode = "last"
  ) |>
  derive_vars_merged(
    dataset_add = ae_dt,
    by_vars = exprs(STUDYID, USUBJID),
    new_vars = exprs(last_AEDT = AEDT),
    order = exprs(AEDT, AESEQ),
    mode = "last"
  ) |>
  derive_vars_merged(
    dataset_add = ds_dt,
    by_vars = exprs(STUDYID, USUBJID),
    new_vars = exprs(last_DSDT = DSDT),
    order = exprs(DSDT, DSSEQ),
    mode = "last"
  )

#### Compute LSTAVLDT ----------
adsl <- adsl |>
  mutate(
    LSTAVLDT = pmax(
      TRTEDT,
      last_VSDT,
      last_AEDT,
      last_DSDT,
      na.rm = TRUE
    )
  ) |>
  select(-last_VSDT, -last_AEDT, -last_DSDT)

#### Save ADSL ####
write.csv(adsl, "question_2_adam/adsl.csv", row.names = FALSE)