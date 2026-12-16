## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment  = "#>",
  eval     = nchar(Sys.getenv("MOSPI_KEY")) > 0
)
old_opt <- options(cli.progress_show_after = Inf)

## ----install, eval=FALSE------------------------------------------------------
# # CRAN
# install.packages("mospiR")
# 
# # Development version
# remotes::install_github("saketkc/mospiR")

## ----key-env------------------------------------------------------------------
library(mospiR)

## ----list-all-----------------------------------------------------------------
datasets <- list_datasets()
cat("Total datasets:", nrow(datasets), "\n")
head(datasets[, c("idno", "title")], 6)

## ----search-------------------------------------------------------------------
plfs <- list_datasets(query = "PLFS")
plfs[, c("idno", "title")]

## ----metadata-----------------------------------------------------------------
get_metadata("DDI-IND-CSO-PLFS-2020-21")

## ----list-files---------------------------------------------------------------
files <- list_files("DDI-IND-NSO-ASI-2019-20")
files[, c("name", "size")]

## ----download-file, eval=FALSE------------------------------------------------
# path <- download_file(
#   dataset_id  = "DDI-IND-NSO-ASI-2019-20",
#   file_name   = "ASI_DATA_2019_20_CSV.zip",
#   folder_path = "data/asi-2019-20"
# )

## ----download-dataset, eval=FALSE---------------------------------------------
# paths <- download_dataset(
#   dataset_id  = "DDI-IND-NSO-ASI-2019-20",
#   folder_path = "data/asi-2019-20",
#   pattern     = "\\.zip$",
#   manifest    = TRUE
# )
# verify_manifest("data/asi-2019-20")

## ----download-missing---------------------------------------------------------
result <- download_file(
  "DDI-IND-NSO-ASI-2019-20", "nonexistent.csv",
  tempdir(),
  .files_cache = files
)

## ----ddi-offline, eval=requireNamespace("xml2", quietly = TRUE)---------------
library(mospiR)
xml_path <- system.file("extdata", "sample-ddi.xml", package = "mospiR")
txt_path <- system.file("extdata", "sample-microdata.txt", package = "mospiR")

ddi <- read_ddi(xml_path)
ddi

# Search variables by label, question text, or value labels
find_variables(ddi, "expenditure")[, c("file", "name", "label")]
find_variables(ddi, "maharashtra", in_values = TRUE)[, c("file", "name", "label")]

# Read fixed-width data and apply variable + value labels
df <- read_microdata(txt_path, ddi = ddi, file = "households", apply_decimals = TRUE)
labelled <- apply_labels(df, ddi = ddi, file = "households")
labelled

# Export to CSV, Parquet, or DuckDB
csv_out <- export_data(labelled, tempfile(fileext = ".csv"))
file.exists(csv_out)
unlink(csv_out)

## ----export-parquet-duckdb, eval=FALSE----------------------------------------
# # Export labelled microdata to Parquet
# apply_labels(df, ddi = ddi, file = "households", output = "households.parquet")
# 
# # Store multiple tables in one DuckDB database
# export_data(labelled, "mospi.duckdb", table = "households")
# esankhyiki_data(
#   "CPI",
#   base_year = "2012", series = "Current", year = "2025", state_code = "99",
#   output = "mospi.duckdb", table = "cpi_2025"
# )

## ----hces-find----------------------------------------------------------------
hces_all <- list_datasets(query = "consumer expenditure")
cat("Matching datasets:", nrow(hces_all), "\n")
hces_all[, c("idno", "title")]

## ----hces-download, eval=FALSE------------------------------------------------
# for (id in hces_all$idno) {
#   download_dataset(id, file.path("data", "hces", id), manifest = TRUE)
# }

## ----esankhyiki, eval=FALSE---------------------------------------------------
# esankhyiki_datasets(query = "CPI")
# esankhyiki_indicators("CPI")
# esankhyiki_filters("PLFS", indicator_code = 1, frequency_code = 1)
# esankhyiki_data(
#   "CPI",
#   base_year = "2012", series = "Current",
#   year = "2025", state_code = "99",
#   limit = 20
# )

## ----install-cli-r, eval=FALSE------------------------------------------------
# mospiR::install_cli()

## ----cli-offline-demo, eval=.Platform$OS.type != "windows" && requireNamespace("xml2", quietly = TRUE)----
xml_path <- system.file("extdata", "sample-ddi.xml", package = "mospiR")
txt_path <- system.file("extdata", "sample-microdata.txt", package = "mospiR")
out_csv <- tempfile(fileext = ".csv")

status <- system2(
  mospi_cli_path(),
  c(
    "read", txt_path, "--ddi", xml_path,
    "--file", "households", "--apply-decimals", "--label", "--out", out_csv
  )
)
status
read.csv(out_csv)
unlink(out_csv)

## ----cleanup, include=FALSE---------------------------------------------------
options(old_opt)

