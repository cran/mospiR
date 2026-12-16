# mospiR 0.2.0

* Added support for public catalog and metadata access: key-free catalog search (`list_datasets()`), acronym-aware cross-portal discovery (`mospi_search()`), public study metadata (`get_metadata()`), and automatic `MOSPI_KEY` / `MOSPI_API_KEY` loading (`mospi_api_key()`).
* Added eSankhyiki aggregate statistics: `esankhyiki_datasets()`, `esankhyiki_indicators()`, `esankhyiki_filters()`, and `esankhyiki_data()` for accessing MoSPI's official indicator tables via the eSankhyiki MCP API.
* DDI codebooks and fixed-width microdata: added DDI-XML parsing and search (`get_ddi()`, `read_ddi()`, `find_variables()`, `view_ddi()`), chunked/streaming fixed-width readers (`read_microdata()`, `apply_labels()`), and Indian survey helpers (`compute_multiplier()`, `build_hhid()`, `mospi_states()`, `standardize_states()`, `read_layout_excel()`).
* Added support for multi-format export: `export_data()` 
* Added command-line interface: `mospi` CLI (`install_cli()`, `mospi_cli_path()`) 

# mospiR 0.1.0

* Initial CRAN submission.
