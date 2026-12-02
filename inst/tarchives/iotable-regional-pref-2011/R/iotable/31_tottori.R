# https://www.pref.tottori.lg.jp/329787.htm
target_iotable_producer_price_31_tottori <- tar_plan(
  tar_change(
    file_iotable_31_tottori_108_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.pref.tottori.lg.jp/secure/1433671/io_H23_108teisei.xls",
      file = "iotable_31_tottori_108_producer_price_competitive_import_ja.xls"
    ),
    change = "0.2.0",
    format = "file"
  ),
  iotable_31_tottori_108_producer_price_competitive_import_ja = read_file_iotable_producer_price_108_31_tottori(
    file = file_iotable_31_tottori_108_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_108_31_tottori <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "生産者価格評価表",
      rows_exclude = 1:3
    ) |>
    io_table_read_headers(
      input_names = c("input_sector_code", "input_sector_name"),
      output_names = c("output_sector_code", "output_sector_name")
    ) |>
    io_table_read_sector_names(
      input_sector_name_glue = "{input_sector_code}_{input_sector_name}",
      output_sector_name_glue = "{output_sector_code}_{output_sector_name}"
    ) |>
    io_table_read_sector_types(
      import_type = "competitive_import",
      industry_total_pattern = industry_total_pattern,
      value_added_total_pattern = value_added_total_pattern,
      final_demand_total_pattern = final_demand_total_pattern,
      export_pattern = "移輸出$",
      import_pattern = "（控除）移輸入$",
      total_pattern = total_pattern
    ) |>
    io_table_read_data(
      value_scale = 1e6,
      # Cells are rounded to whole 百万円, so the published totals differ from
      # the sums of their cells by a few 百万円.
      total_tolerance = 1e-5
    ) |>
    end_step()
}
