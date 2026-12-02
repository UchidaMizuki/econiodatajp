# https://toukei.pref.ishikawa.lg.jp/search/detail.asp?d_id=3212
target_iotable_producer_price_17_ishikawa <- tar_plan(
  tar_change(
    file_iotable_17_ishikawa_190_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://toukei.pref.ishikawa.lg.jp/dl/3212/h23io_190sec.xls",
      file = "iotable_17_ishikawa_190_producer_price_competitive_import_ja.xls"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_17_ishikawa_190_producer_price_competitive_import_ja = read_file_iotable_producer_price_190_17_ishikawa(
    file = file_iotable_17_ishikawa_190_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_190_17_ishikawa <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "1_生産者価格評価表",
      rows_exclude = 1:3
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
    as_step(mutate)(
      across(
        c(input_sector_name, output_sector_name),
        \(x) str_remove_all(x, "\\s")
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
      export_pattern = "移輸出$",
      import_pattern = "（控除）移輸入$",
      total_pattern = total_pattern
    ) |>
    io_table_read_data(
      value_scale = 1e4
    ) |>
    end_step()
}
