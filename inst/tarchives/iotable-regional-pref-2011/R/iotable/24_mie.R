# https://www.pref.mie.lg.jp/DATABOX/00006816699.htm
# https://www.pref.mie.lg.jp/common/content/000910433.xlsx

target_iotable_producer_price_24_mie <- tar_plan(
  tar_change(
    file_iotable_24_mie_188_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.pref.mie.lg.jp/common/content/000664085.xlsx",
      file = "iotable_24_mie_188_producer_price_competitive_import_ja.xlsx"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_24_mie_188_producer_price_competitive_import_ja = read_file_iotable_producer_price_188_24_mie(
    file = file_iotable_24_mie_188_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_188_24_mie <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "4-1w",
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
      import_pattern = import_pattern,
      import_total_pattern = import_total_pattern,
      total_pattern = total_pattern
    ) |>
    io_table_read_data(
      value_scale = 1e6
    ) |>
    end_step()
}
