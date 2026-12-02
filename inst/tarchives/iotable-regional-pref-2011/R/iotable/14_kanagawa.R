# https://www.pref.kanagawa.jp/docs/x6z/tc20/sanren/past.html
target_iotable_producer_price_14_kanagawa <- tar_plan(
  tar_change(
    file_iotable_14_kanagawa_190_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.pref.kanagawa.jp/documents/3239/h23data190.xlsx",
      file = "iotable_14_kanagawa_190_producer_price_competitive_import_ja.xlsx"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_14_kanagawa_190_producer_price_competitive_import_ja = read_file_iotable_producer_price_190_14_kanagawa(
    file = file_iotable_14_kanagawa_190_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_190_14_kanagawa <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "生産者価格評価表（190部門）",
      rows_exclude = 1:2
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
    # Final demand columns have their name in the code row.
    as_step(mutate)(
      output_sector_name = coalesce(output_sector_name, output_sector_code),
      across(
        output_sector_code,
        \(x) x |> str_extract("^\\d+$") |> replace_na("")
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
    as_step(mutate)(
      across(
        c(input_sector_name, output_sector_name),
        \(x) str_remove_all(x, "\\s")
      )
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
