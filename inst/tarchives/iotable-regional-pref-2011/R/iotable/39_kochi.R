# https://www.pref.kochi.lg.jp/doc/sanren23/
target_iotable_producer_price_39_kochi <- tar_plan(
  tar_change(
    file_iotable_39_kochi_108_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.pref.kochi.lg.jp/doc/sanren23/file_contents/H23_108.xls",
      file = "iotable_39_kochi_108_producer_price_competitive_import_ja.xls"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_39_kochi_108_producer_price_competitive_import_ja = read_file_iotable_producer_price_108_39_kochi(
    file = file_iotable_39_kochi_108_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_108_39_kochi <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "取引基本表",
      rows_exclude = 1:4
    ) |>
    # Column names are wrapped over two rows, followed by an empty row.
    io_table_read_headers(
      input_names = c("input_sector_code", "input_sector_name"),
      output_names = c(
        "output_sector_code",
        "output_sector_name_1",
        "output_sector_name_2",
        "output_sector_name_3"
      )
    ) |>
    as_step(mutate)(
      across(starts_with("output_sector_name"), \(x) replace_na(x, ""))
    ) |>
    io_table_read_sector_names(
      input_sector_name_glue = "{input_sector_code}_{input_sector_name}",
      output_sector_name_glue = "{output_sector_code}_{output_sector_name_1}{output_sector_name_2}{output_sector_name_3}"
    ) |>
    io_table_read_sector_types(
      import_type = "competitive_import",
      industry_total_pattern = industry_total_pattern,
      value_added_total_pattern = value_added_total_pattern,
      final_demand_total_pattern = final_demand_total_pattern,
      export_pattern = export_pattern,
      export_total_pattern = "移輸出$",
      import_pattern = import_pattern,
      import_total_pattern = "（控除）移輸入$",
      total_pattern = total_pattern
    ) |>
    io_table_read_data(
      value_scale = 1e6
    ) |>
    end_step()
}
