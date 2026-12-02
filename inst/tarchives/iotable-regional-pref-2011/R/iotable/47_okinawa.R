# https://www.pref.okinawa.jp/toukeika/io/2011/io(2011)top.html
target_iotable_producer_price_47_okinawa <- tar_plan(
  tar_change(
    file_iotable_47_okinawa_401_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.pref.okinawa.jp/toukeika/io/2011/H23okinawa-401dep.xlsx",
      file = "iotable_47_okinawa_401_producer_price_competitive_import_ja.xlsx"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_47_okinawa_401_producer_price_competitive_import_ja = read_file_iotable_producer_price_401_47_okinawa(
    file = file_iotable_47_okinawa_401_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_401_47_okinawa <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "取引基本表",
      rows_exclude = 1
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
      export_pattern = export_pattern,
      import_pattern = import_pattern,
      total_pattern = total_pattern
    ) |>
    # Some empty cells are stored as empty text.
    as_step(mutate)(
      value = map(value, as.character)
    ) |>
    io_table_read_data(
      value_scale = 1e6,
      check_axes = FALSE
    ) |>
    end_step()
}
