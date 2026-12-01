# https://www.toukei.metro.tokyo.lg.jp/sanren/2020/sr20t1.htm
# Tokyo's own two-region (東京都地域/その他地域) interregional table. Both
# regions keep the 本社 (head office) sector as published.
target_iotable_producer_price <- tar_plan(
  tar_change(
    file_iotable_13_tokyo_187_producer_price_competitive_import_ja,
    download_file(
      url = "https://www.toukei.metro.tokyo.lg.jp/sanren/2020/sr20ta_kan11.xlsx",
      destfile = "_targets/user/iotable_13_tokyo_187_producer_price_competitive_import_ja.xlsx"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_13_tokyo_187_producer_price_competitive_import_ja = read_file_iotable_producer_price_13_tokyo(
    file = file_iotable_13_tokyo_187_producer_price_competitive_import_ja
  )
)

# Each sector code's leading letter gives its region and sector type (A-D/K-N:
# industries, E: value added, P/Q: final demand, H9700/T9700: total output;
# A/B/K/L/P: 東京都地域, C/D/M/N/Q: その他地域). The other letters are
# subtotals, dropped here.
read_file_iotable_producer_price_13_tokyo <- function(file) {
  io_table_reader(file, region_type = "multiregional") |>
    io_table_read_cells(
      rows_exclude = 1:4,
      cols_exclude = 1:2
    ) |>
    io_table_read_headers(
      input_names = c("input_sector_code", "input_sector_name"),
      output_names = c("output_sector_code", "output_sector_name")
    ) |>
    as_step(filter)(
      str_detect(input_sector_code, "^[A-E]|^H9700$"),
      str_detect(output_sector_code, "^[K-N]|^[PQ]|^T9700$")
    ) |>
    as_step(mutate)(
      across(
        c(input_sector_code, output_sector_code),
        \(x) {
          case_when(
            str_detect(x, "^[ABKLP]") ~ "1_東京都地域",
            str_detect(x, "^[CDMNQ]") ~ "2_その他地域"
          )
        },
        .names = "{str_remove(.col, '_sector_code')}_region"
      )
    ) |>
    io_table_read_regions(
      input_region_glue = "{input_region}",
      output_region_glue = "{output_region}"
    ) |>
    io_table_read_sector_names(
      input_sector_name_glue = "{input_sector_code}_{input_sector_name}",
      output_sector_name_glue = "{output_sector_code}_{output_sector_name}"
    ) |>
    io_table_read_sector_types(
      import_type = "competitive_import",
      industry_pattern = "^[A-DK-N]",
      value_added_pattern = "^E",
      final_demand_pattern = "^[PQ][679]",
      export_pattern = "^[PQ]80",
      import_pattern = "^[PQ]8[4-6]",
      total_pattern = "^[HT]9700_"
    ) |>
    # Value added belongs to the region of the industry it's paid by, and
    # total output has no region. The region letters are dropped from the
    # sector names so both regions share the same sectors.
    as_step(mutate)(
      input_region = if_else(
        input_sector_type == "value_added",
        output_region,
        input_region
      ),
      across(c(input_region, output_region), \(x) na_if(x, "NA")),
      across(
        c(input_sector_name, output_sector_name),
        \(x) str_remove(x, "^[:upper:]")
      )
    ) |>
    io_table_read_data(
      value_scale = 1e6,
      # The published totals are off by a few raw units (百万円) from the sum
      # of their components, as in this year's 東京都 regional table.
      total_tolerance = 1e-5
    ) |>
    end_step()
}
