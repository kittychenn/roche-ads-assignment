# Roche Coding Assessment
## Overview
Coding assignment for ADS programmer role at Roche

## Repository Structure
```text
roche-ads-assignment/
├── question_1_sdtm/                    # SDTM data preparation and validation
│   ├── 01_create_ds_domain.R           # R script to create DS domain dataset
│   ├── ds.csv                          # Output: DS domain dataset
│   ├── sdtm_ct.csv                     # SDTM controlled terminology
│   └── 01_create_ds_domain.log         # Log file for 01_create_ds_domain.R

├── question_2_adam/                    # ADaM derivations
│   ├── create_adsl.R                   # R script to create ADSL dataset
│   ├── adsl.csv                        # Output: ADSL dataset
│   └── create_adsl.log                 # Log file for create_adsl.R

├── question_3_tlg/                     # Tables, listings, and figures (TLGs)
│   ├── 01_create_ae_summary_table.R    # R script for adverse events summary table
│   ├── 02_create_visualizations.R      # R script for visualizations
│   ├── ae_summary_table.pdf            # Output: AE table
│   ├── plot_ae_severity.png            # Output: AE severity plot
│   ├── plot_top_ae.png                 # Output: Top 10 AE plot
│   ├── 01_create_ae_summary_table.log  # Log file for 01_create_ae_summary_table.R 
│   └── 02_create_visualizations.log    # Log file for 02_create_visualizations.R

└── README.md                           # Documentation
