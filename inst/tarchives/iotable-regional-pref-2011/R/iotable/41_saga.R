# https://www.pref.saga.lg.jp/kiji00347216/index.html
target_iotable_producer_price_41_saga <- tar_plan(
  tar_change(
    file_iotable_41_saga_108_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.pref.saga.lg.jp/kiji00347216/3_47216_1954_up_ib0b1ies.xls",
      file = "iotable_41_saga_108_producer_price_competitive_import_ja.xls"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_41_saga_108_producer_price_competitive_import_ja = read_file_iotable_producer_price_108_41_saga(
    file = file_iotable_41_saga_108_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_108_41_saga <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "1生産者価格評価表",
      rows_exclude = 1:2
    ) |>
    io_table_read_headers(
      input_names = c("input_sector_code", "input_sector_name"),
      output_names = c("output_sector_code", "output_sector_name")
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
      export_pattern = "移輸出計$",
      import_pattern = "（控除）移輸入計$",
      total_pattern = total_pattern
    ) |>
    io_table_read_data(
      value_scale = 1e3
    ) |>
    end_step()
}
