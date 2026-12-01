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

# The sheet's own headers give each sector's 区分 (中間投入/粗付加価値,
# 中間需要/最終需要) and region (東京都地域/その他地域), merged across each
# block, hence the `left-up`/`up-left` directions. `unpivotr::behead()` is
# called directly, as `io_table_read_headers()` renames each column to its
# direction.
read_file_iotable_producer_price_13_tokyo <- function(file) {
  io_table_reader(file, region_type = "multiregional") |>
    io_table_read_cells(
      rows_exclude = 1:2
    ) |>
    as_step(
      function(cells) {
        cells |>
          unpivotr::behead("left-up", input_category) |>
          unpivotr::behead("left-up", input_region) |>
          unpivotr::behead("left", input_sector_code) |>
          unpivotr::behead("left", input_sector_name) |>
          unpivotr::behead("up-left", output_category) |>
          unpivotr::behead("up-left", output_region) |>
          unpivotr::behead("up", output_sector_code) |>
          unpivotr::behead("up", output_sector_name) |>
          unpivotr::pack() |>
          select(starts_with(c("input_", "output_")), value)
      },
      "io_table_read_headers"
    )() |>
    # Drop subtotals (e.g. 内生部門計, 都：輸出計), keeping 生産額.
    as_step(filter)(
      !str_detect(input_sector_name, "計$"),
      !str_detect(output_sector_name, "計$")
    ) |>
    io_table_read_regions(
      input_region_glue = "{input_region}",
      output_region_glue = "{output_region}"
    ) |>
    as_step(mutate)(
      # 生産額 has no region, and value added belongs to the region of the
      # industry that pays it.
      output_region = if_else(
        output_sector_name == "生産額",
        NA,
        output_region
      ),
      input_region = case_when(
        input_sector_name == "生産額" ~ NA,
        input_category == "粗付加価値" ~ output_region,
        .default = input_region
      ),
      # 生産額, exports and imports sit under 粗付加価値/最終需要 in the sheet.
      input_category = if_else(
        input_sector_name == "生産額",
        "生産額",
        input_category
      ),
      output_category = case_when(
        output_sector_name == "生産額" ~ "生産額",
        str_detect(output_sector_name, "^輸出") ~ "輸出",
        str_detect(output_sector_name, "^（控除）") ~ "輸入",
        .default = output_category
      ),
      # Codes lead with a region letter (e.g. K0111 for 東京都地域, M0111 for
      # その他地域); drop it so both regions share the same sectors.
      across(
        c(input_sector_code, output_sector_code),
        \(x) str_remove(x, "^[:upper:]")
      )
    ) |>
    io_table_read_sector_names(
      input_sector_name_glue = "{input_category}/{input_sector_code}_{input_sector_name}",
      output_sector_name_glue = "{output_category}/{output_sector_code}_{output_sector_name}"
    ) |>
    io_table_read_sector_types(
      import_type = "competitive_import",
      industry_pattern = "^中間(投入|需要)/",
      value_added_pattern = "^粗付加価値/",
      final_demand_pattern = "^最終需要/",
      export_pattern = "^輸出/",
      import_pattern = "^輸入/",
      total_pattern = "^生産額/"
    ) |>
    as_step(mutate)(
      across(
        c(input_sector_name, output_sector_name),
        \(x) str_remove(x, "^[^/]+/")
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
