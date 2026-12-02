# https://www.pref.kagawa.lg.jp/tokei/keizai/io/index_2020.html
target_iotable_producer_price_37_kagawa <- tar_plan(
  tar_change(
    file_iotable_37_kagawa_108_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.pref.kagawa.lg.jp/documents/59296/io2020108.xlsx",
      file = "iotable_37_kagawa_108_producer_price_competitive_import_ja.xlsx"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_37_kagawa_108_producer_price_competitive_import_ja = read_file_iotable_producer_price_108_37_kagawa(
    file = file_iotable_37_kagawa_108_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_108_37_kagawa <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "取引基本表",
      rows_exclude = 1
    ) |>
    io_table_read_headers(
      input_names = c("input_sector_code", "input_sector_name"),
      output_names = c("output_sector_code", "output_sector_name")
    ) |>
    # Merged sectors put their two codes and two names on separate lines in
    # the source file (e.g. "341\r\n342"); join them with "・" instead.
    as_step(mutate)(
      across(
        c(
          input_sector_code,
          output_sector_code,
          input_sector_name,
          output_sector_name
        ),
        \(x) str_replace_all(x, "\\r\\n", "・")
      )
    ) |>
    io_table_read_sector_names(
      input_sector_name_glue = "{input_sector_code}_{input_sector_name}",
      output_sector_name_glue = "{output_sector_code}_{output_sector_name}"
    ) |>
    # Sectors without a code in the sheet keep their name alone.
    as_step(mutate)(
      across(
        c(input_sector_name, output_sector_name),
        \(x) str_remove(x, "^(NA)?_")
      )
    ) |>
    io_table_read_sector_types(
      import_type = "competitive_import",
      industry_total_pattern = industry_total_pattern,
      value_added_total_pattern = value_added_total_pattern,
      final_demand_total_pattern = final_demand_total_pattern,
      export_pattern = export_pattern,
      export_total_pattern = export_total_pattern,
      import_pattern = str_c(
        "[（\\(]控除[）\\)][移輸]+入$",
        import_pattern,
        sep = "|"
      ),
      import_total_pattern = import_total_pattern,
      total_pattern = "生産額$"
    ) |>
    io_table_read_data(
      value_scale = 1e6
    ) |>
    end_step()
}
