# https://www.pref.akita.lg.jp/pages/archive/31259
target_iotable_producer_price_05_akita <- tar_plan(
  tar_change(
    file_iotable_05_akita_108_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.pref.akita.lg.jp/uploads/public/archive_0000031259_00/%E5%8F%96%E5%BC%95%E5%9F%BA%E6%9C%AC%E8%A1%A8%E7%AD%89%EF%BC%88%EF%BC%91%EF%BC%90%EF%BC%98%E9%83%A8%E9%96%80%E5%88%86%E9%A1%9E%EF%BC%89.xls",
      file = "iotable_05_akita_108_producer_price_competitive_import_ja.xls"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_05_akita_108_producer_price_competitive_import_ja = read_file_iotable_producer_price_108_05_akita(
    file = file_iotable_05_akita_108_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_108_05_akita <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "取引基本表",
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
    io_table_read_sector_names(
      input_sector_name_glue = "{input_sector_code}_{input_sector_name}",
      output_sector_name_glue = "{output_sector_code}_{output_sector_name}"
    ) |>
    io_table_read_sector_types(
      import_type = "competitive_import",
      industry_total_pattern = industry_total_pattern,
      value_added_total_pattern = value_added_total_pattern,
      final_demand_total_pattern = final_demand_total_pattern,
      export_pattern = "輸移出$",
      import_pattern = "（控除）輸移入$",
      total_pattern = total_pattern
    ) |>
    io_table_read_data(
      value_scale = 1e6
    ) |>
    end_step()
}
