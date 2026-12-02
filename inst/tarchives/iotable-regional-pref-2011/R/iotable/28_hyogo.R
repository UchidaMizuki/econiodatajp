# https://web.pref.hyogo.lg.jp/kk11/hyogoio/hyogoio2011.html
target_iotable_producer_price_28_hyogo <- tar_plan(
  tar_change(
    file_iotable_28_hyogo_188_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://web.pref.hyogo.lg.jp/kk11/hyogoio/documents/hyogoio2011-188bumon.xlsx",
      file = "iotable_28_hyogo_188_producer_price_competitive_import_ja.xlsx"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_28_hyogo_188_producer_price_competitive_import_ja = read_file_iotable_producer_price_188_28_hyogo(
    file = file_iotable_28_hyogo_188_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_188_28_hyogo <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "取引基本表",
      rows_exclude = 1:3,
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
    io_table_read_sector_names(
      input_sector_name_glue = "{input_sector_code}_{input_sector_name}",
      output_sector_name_glue = "{output_sector_code}_{output_sector_name}"
    ) |>
    # The column of 道路貨物輸送 is labelled as 自家輸送, which the table
    # doesn't have as a sector.
    as_step(mutate)(
      output_sector_name = case_match(
        output_sector_name,
        "5732_自家輸送（貨物自動車）" ~ "5722_道路貨物輸送（自家輸送を除く。）",
        .default = output_sector_name
      )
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
    io_table_read_data(
      value_scale = 1e6
    ) |>
    end_step()
}
