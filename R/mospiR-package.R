#' mospiR: Client for India's MoSPI Microdata and eSankhyiki Portals
#'
#' Download and prepare unit-level survey microdata from the MoSPI Microdata
#' Portal (<https://microdata.gov.in>), query aggregate official statistics
#' from eSankhyiki (<https://esankhyiki.mospi.gov.in>), export to CSV, TSV,
#' JSON, Parquet, or DuckDB, and run workflows from the bundled CLI.
#'
#' @section Package options:
#' The following R options configure HTTP behavior and limits:
#' * `mospiR.base_url`: Base NADA API URL (default
#'   `"https://microdata.gov.in/NADA/index.php/api"`).
#' * `mospiR.mcp_url`: Public MoSPI MCP endpoint (default
#'   `"https://mcp.mospi.gov.in/mcp"`).
#' * `mospiR.rate_limit`: Requests per second for `microdata.gov.in` (default
#'   `10 / 60`).
#' * `mospiR.mcp_rate_limit`: Requests per second for `mcp.mospi.gov.in`
#'   (default `30 / 60`).
#' * `mospiR.retry_delay`: Base exponential backoff delay in seconds (default
#'   `2`).
#' * `mospiR.connect_timeout`: Connection timeout in seconds (default `30L`).
#' * `mospiR.low_speed_time`: Abort stalled transfers slower than 1 KB/s for
#'   this many seconds (default `60L`).
#' * `mospiR.max_ddi_bytes`: Maximum local DDI XML file size in bytes (default
#'   `100 * 1024^2`).
#' * `mospiR.cache`: Set `TRUE` to enable persistent disk caching under
#'   [mospi_cache_dir()] (default `FALSE`; also enabled when `MOSPI_CACHE_DIR`
#'   is set).
#' * `mospiR.cache_ttl`: Disk cache lifetime in seconds (default `86400`,
#'   24 hours).
#'
#' @keywords internal
"_PACKAGE"
