# https://www.hkd.mlit.go.jp/ky/ki/keikaku/u23dsn0000001mmi.html
target_iotable_producer_price_01_hokkaido <- tar_plan(
  tar_change(
    file_iotable_01_hokkaido_104_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.hkd.mlit.go.jp/ky/ki/keikaku/u23dsn0000001mmi-att/u23dsn0000001mv4.xlsx",
      file = "iotable_01_hokkaido_104_producer_price_competitive_import_ja.xlsx"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_01_hokkaido_104_producer_price_competitive_import_ja = read_file_iotable_producer_price_104_01_hokkaido(
    file = file_iotable_01_hokkaido_104_producer_price_competitive_import_ja
  ),
)

read_file_iotable_producer_price_104_01_hokkaido <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "第４－１表　取引基本表",
      rows_exclude = 1:2,
      cols_exclude = 3
    ) |>
    io_table_read_headers(
      input_names = c(
        "input_sector_code",
        "input_sector_name"
      ),
      output_names = c(
        "output_sector_code",
        "output_sector_name_1",
        "output_sector_name_2",
        "output_sector_name_3"
      )
    ) |>
    as_step(mutate)(
      across(
        starts_with(c("input", "output")),
        \(x) {
          x |>
            str_remove_all("\\s") |>
            replace_na("")
        }
      )
    ) |>
    io_table_read_sector_names(
      input_sector_name_glue = "{input_sector_code}_{input_sector_name}",
      output_sector_name_glue = "{output_sector_code}_{output_sector_name_1}{output_sector_name_2}{output_sector_name_3}"
    ) |>
    # Sectors without a code in the sheet keep their name alone.
    as_step(mutate)(
      across(
        c(input_sector_name, output_sector_name),
        \(x) str_remove(x, "^(NA)?_")
      )
    ) |>
    # A column label that differs from the row label only in its half-width
    # parentheses. It follows the row label, since the table's other sector
    # names mostly use full-width ones (12 of 13).
    as_step(mutate)(
      output_sector_name = case_match(
        output_sector_name,
        "26_化学最終製品(医薬品を除く。)" ~ "26_化学最終製品（医薬品を除く。）",
        .default = output_sector_name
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
