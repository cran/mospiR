# mospiR <img src="man/figures/logo.png" align="right" height="139" alt="mospiR logo" />

<!-- badges: start -->
[![CRAN status](https://www.r-pkg.org/badges/version/mospiR)](https://CRAN.R-project.org/package=mospiR)
<!-- badges: end -->

mospiR is an R client and bash CLI for India's Ministry of Statistics and Programme Implementation (MoSPI).
It supports both MoSPI data portals:

- [MoSPI Microdata Portal](https://microdata.gov.in): search unit-level surveys, inspect metadata, download files  parse DDI codebooks, and read and label fixed-width microdata.
- [eSankhyiki Portal](https://esankhyiki.mospi.gov.in): query aggregate official statistics datasets (PLFS, CPI, WPI, IIP, NAS/GDP, ASI, HCES, NFHS, UDISE, NSS 71–80, Energy, Environment, and more) via MoSPI's public MCP endpoint. This does not require an API key.

## Installation

```r
# CRAN
install.packages("mospiR")

# Development version
remotes::install_github("saketkc/mospiR")
```

## Setup

Catalog search (`list_datasets()`), study metadata (`get_metadata()`), and DDI codebooks (`get_ddi()`) use public portal endpoints. They do not need an API key.

To list and download survey files:

1. Get an API key from [microdata.gov.in](https://microdata.gov.in).
2. Add the key to `~/.Renviron` and start R again:

```
MOSPI_KEY=your-key-here
```

Functions read `MOSPI_KEY` (or `MOSPI_API_KEY`) automatically through `mospi_api_key()`. You can also pass `api_key` directly.

## Usage

### Search datasets and inspect metadata

`list_datasets()` fetches the full catalog in one request and keeps it in memory for the R session. `query` searches titles, `idno` codes, and collection names.

```r
library(mospiR)

# All datasets (cached in the session; set refresh = TRUE to reload)
all <- list_datasets()

# Search by survey name, acronym, or title
plfs <- list_datasets(query = "PLFS")
asi  <- list_datasets(query = "ASI")

# Inspect study metadata (no API key needed)
get_metadata("DDI-IND-CSO-PLFS-2020-21")
```

### List and download files

```r
files <- list_files("DDI-IND-MOSPI-NSSO-68Rnd-Sch2.0-July2011-June2012")
files[, c("name", "size")]

# Download a single file (skips if already downloaded unless overwrite = TRUE)
download_file(
  dataset_id  = "DDI-IND-MOSPI-NSSO-68Rnd-Sch2.0-July2011-June2012",
  file_name   = "Nss68_1.0_Type2_new format.rar",
  folder_path = "data/nss68"
)

# Download all matching files and record MD5 checksums
download_dataset(
  dataset_id  = "DDI-IND-MOSPI-NSSO-68Rnd-Sch2.0-July2011-June2012",
  folder_path = "data/nss68",
  pattern     = "\\.zip$",
  manifest    = TRUE
)

# Verify downloaded files against mospi-manifest.csv
verify_manifest("data/nss68")
```

### Extract archives

```r
extract_archive("data/nss68/Nss68_1.0_Type2_new format.rar")
```

### Read DDI codebooks, fixed-width files, and value labels

Install the optional `xml2` package (`install.packages("xml2")`) to work with DDI codebooks.

```r
# Download and parse a DDI codebook (no API key needed)
ddi <- get_ddi("DDI-IND-CSO-PLFS-2020-21")
ddi

# Search variables by name, label, question text, or category labels
find_variables(ddi, "education")
find_variables(ddi, "urban", in_values = TRUE)

# Read a fixed-width text file in chunks, apply variable + value labels, and export
df <- read_microdata("data/plfs/HHRV.TXT", ddi = ddi, file = "hhrv")
df <- apply_labels(df, ddi = ddi, file = "hhrv", output = "hhrv.parquet")

# Or store multiple tables in one DuckDB database
export_data(df, "mospi.duckdb", table = "plfs_hhrv")
```

For surveys distributed as binary `.Nesstar` files, use [nesstarR](https://nesstarr.saketlab.org).

### Query eSankhyiki aggregate statistics (no API key)

Query official tables from [esankhyiki.mospi.gov.in](https://esankhyiki.mospi.gov.in) in four steps:

```r
# 1. List available datasets (cached in the session)
esankhyiki_datasets()
esankhyiki_datasets(query = "inflation")

# 2. Inspect indicators or required options
esankhyiki_indicators("PLFS")
esankhyiki_indicators("CPI")

# 3. Inspect valid filter codes
f <- esankhyiki_filters("PLFS", indicator_code = 1, frequency_code = 1)
f

# 4. Fetch statistical tables (set all_pages = TRUE for multi-page queries)
cpi <- esankhyiki_data(
  "CPI",
  base_year = "2012", series = "Current",
  year = "2025", state_code = "99",
  limit = 100
)

plfs <- esankhyiki_data(
  "PLFS",
  indicator_code = 1, frequency_code = 1,
  year = "PLFS 2024", state_code = 99,
  all_pages = TRUE
)
```

## Command-line interface (CLI)

You can run mospiR directly from bash or zsh without opening R or RStudio.
After installing `mospiR`, run `install_cli()` once in R to link `mospi` onto your `PATH` (symlink on macOS/Linux, `mospi.cmd` wrapper on Windows):

```r
mospiR::install_cli()
```

Or link the executable returned by `mospi_cli_path()` manually:

```bash
mkdir -p ~/.local/bin
ln -sf "$(Rscript -e 'cat(mospiR::mospi_cli_path())')" ~/.local/bin/mospi
```

Then run microdata or eSankhyiki commands straight from the terminal:

```bash
# Microdata catalog and DDI variable search (no API key needed)
mospi datasets --query PLFS
mospi info DDI-IND-CSO-PLFS-2020-21
mospi vars DDI-IND-CSO-PLFS-2020-21 education --format csv

# Download, verify, extract, and convert fixed-width microdata to CSV, Parquet, or DuckDB
mospi download DDI-IND-NSO-ASI-2020-21 data/asi --pattern 'Csv\.zip$' --manifest
mospi manifest verify data/asi
mospi extract data/asi/ASI_DATA_2020_21_CSV.zip
mospi read data/raw.txt --ddi 206 --file hhrv --label --out hhrv.parquet
mospi read data/raw.txt --ddi 206 --file hhrv --label --out mospi.duckdb --table plfs_hhrv

# Query eSankhyiki aggregate statistics directly into CSV, Parquet, or DuckDB (no API key)
mospi search PLFS
mospi stats datasets --query labour
mospi stats indicators PLFS
mospi stats filters PLFS indicator_code=1 frequency_code=1
mospi stats data CPI base_year=2012 series=Current year=2025 state_code=99 --out cpi_2025.parquet
mospi stats data CPI base_year=2012 series=Current year=2025 state_code=99 --out mospi.duckdb --table cpi_2025

# Stream large fixed-width files directly to Parquet/DuckDB without loading into RAM
mospi read data/plfs/PERV1.TXT --ddi 206 --file perv1 --label --stream --out perv1.parquet

# Diagnostics & shell tab-completion
mospi sitrep
eval "$(mospi completion zsh)"   # or: eval "$(mospi completion bash)"
```

## Survey helpers & diagnostics

```r
# Official NSS/PLFS/HCES/ASI sampling multipliers (prints exact formula used)
w <- compute_multiplier(df, survey = "plfs")

# Composite zero-padded household ID
hhid <- build_hhid(df)

# Harmonize MoSPI state names and 2-digit Census / NSS codes (fixes Gujrat, Maharastra, Andhra Pardesh, ...)
standardize_states(c("07", 27, "Gujrat", "Maharastra", "Andhra Pardesh"))

# Searchable HTML codebook in your browser / RStudio Viewer
view_ddi(ddi)

# Opt-in persistent disk cache (set options(mospiR.cache = TRUE) in R or MOSPI_CACHE=true for R + CLI)
options(mospiR.cache = TRUE)
mospi_cache_info()

# Environment & backend diagnostics (masks MOSPI_KEY)
mospi_sitrep()
```

## Indian public data ecosystem

Checkout our related packages:

- [nesstarR](https://nesstarr.saketlab.org): Native C reader for `.Nesstar` binary survey archives (CRAN)
- [censusindia](https://censusindia.saketlab.org): Indian Census boundaries and tables (CRAN)
- [BharatViz](https://bharatviz.saketlab.org): Publication-ready choropleth maps of India

