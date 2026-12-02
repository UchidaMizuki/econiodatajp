# https://www.rieti.go.jp/jp/database/r-io2011/index.html
# RIETI never names this table's sector granularity with a classification
# tier (the database page only ever calls it the 31-sector table -- 30
# sectors plus 本社), so `sector_class` is that count itself ("31"), the
# same convention as the block tarchives.
target_iotable_producer_price <- tar_plan(
  tar_change(
    file_iotable_nation_31_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.rieti.go.jp/jp/database/r-io2011/data/i-preio2011.xlsx",
      file = "iotable_nation_31_producer_price_competitive_import_ja.xlsx"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_nation_31_producer_price_competitive_import_ja = read_file_iotable_producer_price_31(
    file = file_iotable_nation_31_producer_price_competitive_import_ja
  ),

  # https://www.toukei.metro.tokyo.lg.jp/sanren/2011/sr11t1.htm
  # Tokyo's own two-region (東京都地域/その他地域) interregional table. Both
  # regions keep the 本社 (head office) sector as published.
  tar_change(
    file_iotable_13_tokyo_190_producer_price_competitive_import_ja,
    tar_download_file(
      url = "https://www.toukei.metro.tokyo.lg.jp/sanren/2011/sr11ta_kan11.xlsx",
      file = "iotable_13_tokyo_190_producer_price_competitive_import_ja.xlsx"
    ),
    change = "0.1.0",
    format = "file"
  ),
  iotable_13_tokyo_190_producer_price_competitive_import_ja = read_file_iotable_producer_price_13_tokyo(
    file = file_iotable_13_tokyo_190_producer_price_competitive_import_ja
  )
)

read_file_iotable_producer_price_31 <- function(file) {
  io_table_reader(file, region_type = "multiregional") |>
    io_table_read_cells(
      sheets = "2011都道府県間表",
      rows_exclude = 1:4
    ) |>
    io_table_read_headers(
      input_names = c(
        "input_region_code",
        "input_region_name",
        "input_sector_code",
        "input_sector_name"
      ),
      output_names = c(
        "output_region_code",
        "output_region_name",
        "output_sector_code",
        "output_sector_name"
      )
    ) |>
    io_table_read_regions(
      input_region_glue = "{input_region_code}_{input_region_name}",
      output_region_glue = "{output_region_code}_{output_region_name}"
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
    io_table_read_sector_types(
      import_type = "competitive_import",
      industry_total_pattern = "内生部門計$",
      value_added_total_pattern = "粗付加価値部門計$",
      final_demand_total_pattern = "県内最終需要計$",
      export_pattern = "輸出$",
      import_pattern = "（控除）輸入$",
      total_pattern = "県内生産額$"
    ) |>
    as_step(filter)(
      !if_any(
        c(input_region, output_region),
        \(x) str_detect(x, "都道府県合計$")
      )
    ) |>
    as_step(mutate)(
      across(
        input_region,
        \(x) {
          case_when(
            input_sector_type == "value_added" & str_detect(x, "列の当該県") ~
              output_region,
            input_sector_type == "total" ~ NA,
            .default = input_region
          )
        }
      )
    ) |>
    io_table_read_data(
      value_scale = 1e6
    ) |>
    end_step()
}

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
    io_table_read_sector_names(
      input_sector_name_glue = "{input_sector_code}_{input_sector_name}",
      output_sector_name_glue = "{output_sector_code}_{output_sector_name}"
    ) |>
    # Sector types are already set above, so they are used as they are
    # instead of matching sector names with `io_table_read_sector_types()`.
    as_step(rename, "io_table_read_sector_types")(
      input_sector_type = input_type,
      output_sector_type = output_type
    ) |>
    io_table_read_data(
      value_scale = 1e6
    ) |>
    end_step()
}
