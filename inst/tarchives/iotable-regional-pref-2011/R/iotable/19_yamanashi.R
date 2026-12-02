# https://www.pref.yamanashi.jp/toukei_2/HP/23renkan.html
target_iotable_producer_price_19_yamanashi <- tar_plan(
  tar_change(
    file_iotable_19_yamanashi_190_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.pref.yamanashi.jp/toukei_2/HP/DATA/23renkan-190bumon.xlsx",
      file = "iotable_19_yamanashi_190_producer_price_competitive_import_ja.xlsx"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_19_yamanashi_190_producer_price_competitive_import_ja = read_file_iotable_producer_price_190_19_yamanashi(
    file = file_iotable_19_yamanashi_190_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_190_19_yamanashi <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "基本表",
      rows_exclude = 1,
      cols_exclude = 1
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
    # Row labels that differ from the column labels.
    as_step(mutate)(
      input_sector_name = case_match(
        input_sector_name,
        "0621_窯業原料鉱物" ~ "0621_石炭・石油・天然ガス",
        "5722_道路貨物輸送（除自家輸送）" ~ "5722_道路貨物輸送（自家輸送を除く。）",
        .default = input_sector_name
      )
    ) |>
    io_table_read_sector_types(
      import_type = "competitive_import",
      industry_total_pattern = industry_total_pattern,
      value_added_total_pattern = value_added_total_pattern,
      final_demand_total_pattern = final_demand_total_pattern,
      export_pattern = export_pattern,
      export_total_pattern = export_total_pattern,
      import_pattern = str_c(import_pattern, "移入$", sep = "|"),
      import_total_pattern = import_total_pattern,
      total_pattern = total_pattern
    ) |>
    io_table_read_data(
      value_scale = 1e6,
      total_tolerance = 1e-5
    ) |>
    end_step()
}
