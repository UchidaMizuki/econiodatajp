# https://www.toukei.metro.tokyo.lg.jp/sanren/2011/sr11t1.htm
target_iotable_producer_price_13_tokyo <- tar_plan(
  tar_change(
    file_iotable_13_tokyo_190_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.toukei.metro.tokyo.lg.jp/sanren/2011/sr11ta_nai11.xls",
      file = "iotable_13_tokyo_190_producer_price_competitive_import_ja.xls"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_13_tokyo_190_producer_price_competitive_import_ja = read_file_iotable_producer_price_190_13_tokyo(
    file = file_iotable_13_tokyo_190_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_190_13_tokyo <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "(地域内表）取引基本表　統合小分類",
      rows_exclude = 1:3,
      cols_exclude = 1
    ) |>
    io_table_read_headers(
      input_names = c("input_sector_code", "input_sector_name"),
      output_names = c("output_sector_code", "output_sector_name")
    ) |>
    # Codes start with a letter for the block of the table. The block "Q" is
    # deducted as imports and repeats names of final demand sectors, so its
    # letter is kept.
    as_step(mutate)(
      across(
        c(input_sector_code, output_sector_code),
        \(x) str_remove(x, "^[A-PR-Z]")
      )
    ) |>
    io_table_read_sector_names(
      input_sector_name_glue = "{input_sector_code}_{input_sector_name}",
      output_sector_name_glue = "{output_sector_code}_{output_sector_name}"
    ) |>
    as_step(filter)(
      !str_detect(input_sector_name, "財・サービス内生部門計$"),
      !str_detect(output_sector_name, "財・サービス内生部門計$")
    ) |>
    io_table_read_sector_types(
      import_type = "competitive_import",
      industry_total_pattern = industry_total_pattern,
      value_added_total_pattern = value_added_total_pattern,
      final_demand_total_pattern = final_demand_total_pattern,
      export_pattern = export_pattern,
      export_total_pattern = export_total_pattern,
      import_pattern = str_c(import_pattern, "_移入$", "^Q", sep = "|"),
      import_total_pattern = import_total_pattern,
      total_pattern = total_pattern
    ) |>
    io_table_read_data(
      value_scale = 1e6
    ) |>
    end_step()
}
