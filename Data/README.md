# Data (private folder)

**Source:** National Institute of Statistics of Rwanda (NISR), *Rwanda Labour Force Survey 2025*
(catalogue RWA-NISR-RLFS-2025-v0.1, https://microdata.statistics.gov.rw/index.php/catalog/125).
The annual file pools the four quarterly rounds of 2025.

| File | Content | Share? |
|---|---|---|
| `RW_LFS2025.dta` | Raw NISR microdata (input of `01_Data_Preparation_and_EDA.Rmd`) | **No** |
| `model_data.rds`, `eda_data.rds` | Cleaned person-records (created by the first Rmd) | **No** |
| `split.rds`, `trained_models.rds`, `locked_protocol.rds` | Train/test split and fitted models (contain records) | **No** |
| `app_eda_tables.rds` | Aggregated tables for the app (groups under 30 records suppressed) | yes |
| `data_dictionary.csv`, `leakage_audit.csv` | Predictor dictionary and excluded variables | yes |
| `group_members.csv` | Group members (report cover and app) | yes |

Do not publish or redistribute the raw file or any record-level file without NISR authorisation.
The web app (folder `App/`: `assets/*.csv` + `model/locked_model.rds`) contains aggregated tables and a model
without training records only.
