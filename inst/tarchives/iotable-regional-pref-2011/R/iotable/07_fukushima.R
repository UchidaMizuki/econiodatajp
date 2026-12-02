# https://www.pref.fukushima.lg.jp/sec/11045b/sangyourenkan23.html
target_iotable_producer_price_07_fukushima <- tar_plan(
  tar_change(
    file_iotable_07_fukushima_107_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.pref.fukushima.lg.jp/uploaded/attachment/158531.xlsx",
      file = "iotable_07_fukushima_107_producer_price_competitive_import_ja.xlsx"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_07_fukushima_107_producer_price_competitive_import_ja = read_file_iotable_producer_price_107_07_fukushima(
    file = file_iotable_07_fukushima_107_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_107_07_fukushima <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "生産者価格評価表",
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
    # Column labels that differ from the row labels.
    as_step(mutate)(
      output_sector_name = case_match(
        output_sector_name,
        "11_肥料・有機質肥料（別掲を除く。）" ~ "11_飼料・有機質肥料（別掲を除く。）",
        "59_その他の輸送機械" ~ "59_その他の輸送機械・同修理",
        .default = output_sector_name
      )
    ) |>
    io_table_read_sector_types(
      import_type = "competitive_import",
      industry_total_pattern = industry_total_pattern,
      value_added_total_pattern = value_added_total_pattern,
      final_demand_total_pattern = final_demand_total_pattern,
      # 輸出 is shown both in detail and in total (輸出計).
      export_pattern = "(輸出|移出)計$",
      export_total_pattern = "輸移出計$",
      import_pattern = "[（\\(]控除[）\\)](輸入|移入)計$",
      import_total_pattern = "輸移入計$",
      total_pattern = total_pattern
    ) |>
    io_table_read_data(
      value_scale = 1e6
    ) |>
    end_step()
}
