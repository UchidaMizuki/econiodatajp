# https://www.pref.ibaraki.jp/kikaku/tokei/fukyu/tokei/betsu/sangyo/io23/index.html
target_iotable_producer_price_08_ibaraki <- tar_plan(
  tar_change(
    file_iotable_08_ibaraki_190_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.pref.ibaraki.jp/kikaku/tokei/fukyu/tokei/betsu/sangyo/io23/documents/io23-190-fix.xls",
      file = "iotable_08_ibaraki_190_producer_price_competitive_import_ja.xls"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_08_ibaraki_190_producer_price_competitive_import_ja = read_file_iotable_producer_price_190_08_ibaraki(
    file = file_iotable_08_ibaraki_190_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_190_08_ibaraki <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "1 生産者価格評価表",
      rows_exclude = 1
    ) |>
    io_table_read_headers(
      input_names = c(
        "input_sector_code",
        "input_sector_name"
      ),
      output_names = c(
        "output_sector_code",
        "output_sector_name"
      )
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
      export_pattern = export_pattern,
      export_total_pattern = export_total_pattern,
      import_pattern = import_pattern,
      import_total_pattern = import_total_pattern,
      total_pattern = total_pattern
    ) |>
    io_table_read_data(
      value_scale = 1e6
    ) |>
    end_step()
}
