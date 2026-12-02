# https://www.pref.miyagi.jp/soshiki/toukei/rennkann.html
target_iotable_producer_price_04_miyagi <- tar_plan(
  tar_change(
    file_iotable_04_miyagi_110_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.pref.miyagi.jp/documents/27447/h23_110bumon.xlsx",
      file = "iotable_04_miyagi_110_producer_price_competitive_import_ja.xlsx"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_04_miyagi_110_producer_price_competitive_import_ja = read_file_iotable_producer_price_110_04_miyagi(
    file = file_iotable_04_miyagi_110_producer_price_competitive_import_ja
  ),
)

# The sheet is laid out in pages, two high and eleven wide, and each page
# repeats the labels of the rows (columns B:E of the left pages) and of the
# columns (rows 4:8 of the upper pages). Sector names are in different header
# rows and columns by block: industries have a code and a name, and the other
# sectors only a name, in one of the upper rows or left columns.
read_file_iotable_producer_price_110_04_miyagi <- function(file) {
  io_table_reader(file) |>
    io_table_read_cells(
      sheets = "H23生産者価格評価表（110部門）",
      # Title, column labels repeated on the lower pages, and notes
      rows_exclude = c(1:3, 70:76, 136:137),
      # Row labels repeated on the right pages
      cols_exclude = c(
        20:23,
        38:41,
        56:59,
        74:77,
        91:94,
        108:111,
        125:128,
        142:145,
        159:162,
        176:179
      )
    ) |>
    io_table_read_headers(
      input_names = c(
        "input_sector_name_1",
        "input_sector_name_2",
        "input_sector_code",
        "input_sector_name"
      ),
      output_names = c(
        "output_sector_name_1",
        "output_sector_name_2",
        "output_sector_name_3",
        "output_sector_code",
        "output_sector_name"
      )
    ) |>
    as_step(mutate)(
      input_sector_name = coalesce(
        input_sector_name,
        input_sector_name_2,
        input_sector_name_1
      ),
      output_sector_name = coalesce(
        output_sector_name,
        output_sector_name_3,
        output_sector_name_2,
        output_sector_name_1
      ),
      across(
        c(input_sector_name, output_sector_name),
        \(x) {
          x |>
            str_remove_all("\\s") |>
            # e.g. "県内需要合計③＝①＋②" -> "県内需要合計"
            str_remove("[①-⑳].*$")
        }
      ),
      across(c(input_sector_code, output_sector_code), \(x) replace_na(x, ""))
    ) |>
    as_step(select)(!matches("_sector_name_\\d$")) |>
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
    io_table_read_sector_types(
      import_type = "competitive_import",
      industry_total_pattern = industry_total_pattern,
      value_added_total_pattern = value_added_total_pattern,
      final_demand_total_pattern = final_demand_total_pattern,
      export_pattern = "^移輸出$",
      import_pattern = "^（控除）移輸入$",
      total_pattern = total_pattern
    ) |>
    io_table_read_data(
      value_scale = 1e6
    ) |>
    end_step()
}
