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

# Reads the sheet's own headers: 区分 (中間投入/粗付加価値, 中間需要/最終需要),
# region (東京都地域/その他地域), sector code and sector name. 区分 and
# region are merged cells spanning each block, so they are read with the
# `left-up`/`up-left` directions.
read_file_iotable_producer_price_13_tokyo <- function(file) {
  io_table_reader(file, region_type = "multiregional") |>
    io_table_read_cells(
      rows_exclude = 1:2
    ) |>
    io_table_read_headers(
      input_names = c(
        `left-up` = "input_category",
        `left-up` = "input_region",
        "input_sector_code",
        "input_sector_name"
      ),
      output_names = c(
        `up-left` = "output_category",
        `up-left` = "output_region",
        "output_sector_code",
        "output_sector_name"
      )
    ) |>
    # Drop subtotals (e.g. 内生部門計, 都：輸出計). 生産額 is kept.
    as_step(filter)(
      !str_detect(input_sector_name, "計$"),
      !str_detect(output_sector_name, "計$")
    ) |>
    io_table_read_regions(
      input_region_glue = "{input_region}",
      output_region_glue = "{output_region}"
    ) |>
    as_step(mutate)(
      # 生産額 has no region.
      output_region = if_else(
        output_sector_name == "生産額",
        NA,
        output_region
      ),
      # Value added belongs to the region of the industry that pays it.
      input_region = case_when(
        input_sector_name == "生産額" ~ NA,
        input_category == "粗付加価値" ~ output_region,
        .default = input_region
      ),
      # Sector type of each row and column.
      input_type = case_when(
        input_sector_name == "生産額" ~ "total",
        input_category == "中間投入" ~ "industry",
        input_category == "粗付加価値" ~ "value_added"
      ),
      output_type = case_when(
        output_sector_name == "生産額" ~ "total",
        str_detect(output_sector_name, "^輸出") ~ "export",
        str_detect(output_sector_name, "^（控除）") ~ "import",
        output_category == "中間需要" ~ "industry",
        output_category == "最終需要" ~ "final_demand"
      ),
      # Sector codes start with a region letter (e.g. K0111 for 東京都地域,
      # M0111 for その他地域). Drop it so both regions share the same sectors.
      across(
        c(input_sector_code, output_sector_code),
        \(x) str_remove(x, "^[:upper:]")
      )
    ) |>
    # 区分 is no longer needed once each sector's type is set.
    as_step(select)(!c(input_category, output_category)) |>
    # `io_table_read_sector_types()` only looks at sector names, so each name
    # is temporarily prefixed with its type (e.g. "industry/0111_穀類") and
    # the prefix is removed right after.
    io_table_read_sector_names(
      input_sector_name_glue = "{input_type}/{input_sector_code}_{input_sector_name}",
      output_sector_name_glue = "{output_type}/{output_sector_code}_{output_sector_name}"
    ) |>
    io_table_read_sector_types(
      import_type = "competitive_import",
      industry_pattern = "^industry/",
      value_added_pattern = "^value_added/",
      final_demand_pattern = "^final_demand/",
      export_pattern = "^export/",
      import_pattern = "^import/",
      total_pattern = "^total/"
    ) |>
    as_step(mutate)(
      across(
        c(input_sector_name, output_sector_name),
        \(x) str_remove(x, "^[a-z_]+/")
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
