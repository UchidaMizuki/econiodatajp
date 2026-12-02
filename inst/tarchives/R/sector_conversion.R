# Correspondence from each prefecture's industry sectors to the national small
# sectors (統合小分類) of the same year, served by
# `io_sector_conversion_get(region_class = "pref", year = ..., region = ...,
# axis = ...)` and usable directly as `econio::io_reclass()` data. A
# prefectural pipeline declares its targets with
# `sector_conversion_targets(year)`.
#
# Each prefectural table has one hand-edited CSV file (UTF-8, opens in Excel),
# `sector_conversion/{region}_{sector_class}.csv` in the pipeline directory,
# named after the table as in `io_table_available` (e.g. `13_tokyo_187.csv`).
# Its columns are `sector_name_pref`, `sector_class_nation`, and
# `sector_name_nation`, with one row per pair of a prefectural sector and a
# national sector of any class (`"basic"`, `"small"`, `"medium"`, or
# `"large"`) that it covers.
#
# A prefectural sector without rows must have exactly the name of a national
# sector (code included), and is matched to it. A sector with no national
# counterpart, e.g. Tokyo's "1000_本社", is listed with
# `sector_class_nation = "pref"` and its own name, so that it's kept as it is.
#
# National sectors are expanded to their small sectors:
# - One prefectural sector to one small sector, or several prefectural sectors
#   to the same small sector (aggregation), each get weight 1.
# - A prefectural sector may be split over several small sectors, by their
#   national output, only when no other prefectural sector maps to any of
#   them: it then wholly contains them, and aggregating back gives the
#   prefectural table exactly.
# - Otherwise, map it only to the small sector(s) of its main content in the
#   prefecture's classification table, and leave the others empty in that
#   prefecture (e.g. Miyagi's 0111, also mapped from its 米 sector, or the
#   national sectors merged into others in the 2015 Okinawa table). The check
#   on shared small sectors below enforces this.
# Only industry sectors are covered: value added and final demand sectors are
# kept as they are by `econio::io_reclass()`.

# Targets of the national tables of `year` used for the weights, and of the
# conversion of each prefectural table with a CSV file.
sector_conversion_targets <- function(year) {
  files <- fs::dir_ls("sector_conversion", glob = "*.csv")

  list(
    econiodatajp::io_table_target(
      iotable_nation_small,
      region_class = "nation",
      year = year,
      sector_class = "small"
    ),
    econiodatajp::io_sector_conversion_target(
      sector_conversion_nation,
      region_class = "nation",
      year = year,
      axis = "input"
    ),
    purrr::map(files, function(file) {
      # e.g. "13_tokyo_187.csv" -> "13_tokyo", "187"
      file_name <- stringr::str_match(
        fs::path_file(file),
        "^(.+)_([^_]+)\\.csv$"
      )
      if (is.na(file_name[, 1])) {
        cli::cli_abort(
          "{.file {file}} must be named {.file {{region}}_{{sector_class}}.csv}."
        )
      }
      region <- file_name[, 2]
      sector_class_pref <- file_name[, 3]

      file_target <- stringr::str_c("file_sector_conversion_", region)
      iotable <- rlang::sym(stringr::str_glue(
        "iotable_{region}_{sector_class_pref}_producer_price_competitive_import_ja"
      ))

      conversion_targets <- purrr::map(c("input", "output"), function(axis) {
        tar_target_raw(
          stringr::str_glue("sector_conversion_{region}_{axis}_ja"),
          rlang::call2(
            "read_sector_conversion",
            file = rlang::sym(file_target),
            iotable = iotable,
            axis = axis,
            sector_class_pref = sector_class_pref,
            iotable_nation_small = quote(iotable_nation_small),
            sector_conversion_nation = quote(sector_conversion_nation)
          )
        )
      })

      list(
        tar_target_raw(file_target, as.character(file), format = "file"),
        conversion_targets
      )
    })
  )
}

# Build the conversion of the industry sectors on one axis of a prefectural
# table to the national small sectors, with weights that sum to 1 for each
# prefectural sector.
read_sector_conversion <- function(
  file,
  iotable,
  axis,
  sector_class_pref,
  iotable_nation_small,
  sector_conversion_nation
) {
  # Each check guards against an error that would otherwise pass silently.
  check <- function(values, message) {
    if (length(values) > 0) {
      cli::cli_abort(c(
        "{.file {file}}: {message}",
        x = "{.val {unique(values)}}"
      ))
    }
  }

  # National sectors of every class, each with the small sectors it covers.
  basic <- sector_conversion_nation |>
    dplyr::filter(
      .data$sector_type == "industry",
      .data$sector_class_from == "basic"
    )
  nation <- dplyr::inner_join(
    basic |>
      dplyr::select(
        "sector_name_from",
        sector_class = "sector_class_to",
        sector_name = "sector_name_to"
      ),
    basic |>
      dplyr::filter(.data$sector_class_to == "small") |>
      dplyr::select("sector_name_from", sector_name_small = "sector_name_to"),
    by = "sector_name_from"
  ) |>
    dplyr::distinct(
      .data$sector_class,
      .data$sector_name,
      .data$sector_name_small
    )

  # Industry sectors of the table, on this axis and on either axis.
  industry_names <- function(sector) {
    econio::io_sector_name(sector)[econio::io_sector_type(sector) == "industry"]
  }
  sector_names <- industry_names(dimnames(iotable)[[axis]]$sector)
  table_names <- c(
    industry_names(dimnames(iotable)$input$sector),
    industry_names(dimnames(iotable)$output$sector)
  )

  # 1. Read the CSV file.
  conversion <- utils::read.csv(
    file,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    na.strings = character()
  ) |>
    dplyr::rename(
      sector_name_from = "sector_name_pref",
      sector_class = "sector_class_nation",
      sector_name = "sector_name_nation"
    ) |>
    dplyr::distinct()
  pref_rows <- conversion$sector_class == "pref"
  unknown_nation <- conversion[!pref_rows, ] |>
    dplyr::anti_join(nation, by = c("sector_class", "sector_name"))
  check(
    setdiff(conversion$sector_name_from, table_names),
    "not industry sectors of the table"
  )
  check(
    stringr::str_c(
      unknown_nation$sector_class,
      " ",
      unknown_nation$sector_name
    ),
    "not national sectors of the given class"
  )
  check(
    conversion$sector_name_from[
      pref_rows & conversion$sector_name != conversion$sector_name_from
    ],
    "\"pref\" rows must keep their own name"
  )

  # 2. Add sectors without rows, matched to the national sector of exactly the
  # same name.
  automatic <- tibble::tibble(
    sector_name_from = setdiff(sector_names, conversion$sector_name_from)
  ) |>
    dplyr::left_join(
      dplyr::distinct(nation, .data$sector_class, .data$sector_name),
      by = c(sector_name_from = "sector_name"),
      keep = TRUE
    )
  check(
    automatic$sector_name_from[is.na(automatic$sector_name)],
    "no CSV rows and no national sector of the same name"
  )
  conversion <- dplyr::bind_rows(conversion, automatic) |>
    dplyr::filter(.data$sector_name_from %in% sector_names)

  # 3. Expand national sectors to their small sectors.
  small <- conversion |>
    dplyr::inner_join(nation, by = c("sector_class", "sector_name")) |>
    dplyr::distinct(.data$sector_name_from, .data$sector_name_small) |>
    dplyr::mutate(n_small = dplyr::n(), .by = "sector_name_from")
  # A sector split over several small sectors can't share them with another
  # sector, or the split would mix sectors of different granularity.
  shared <- small |>
    dplyr::filter(
      dplyr::n() > 1 & any(.data$n_small > 1),
      .by = "sector_name_small"
    )
  check(
    stringr::str_c(shared$sector_name_from, " -> ", shared$sector_name_small),
    "sectors split over small sectors share them with other sectors"
  )

  # 4. Weight the small sectors of each prefectural sector by national output.
  output_small <- tibble::as_tibble(
    econio::io_total_output(iotable_nation_small)
  )
  output_small <- tibble::tibble(
    sector_name_small = econio::io_sector_name(output_small$input$sector),
    output = output_small$.
  )
  # A sector mapped to a single small sector takes all of it, even when its
  # national output is 0 (e.g. 鉄屑 in the 2015 table).
  small <- small |>
    dplyr::left_join(output_small, by = "sector_name_small") |>
    dplyr::mutate(
      weight = if (dplyr::n() == 1) 1 else .data$output / sum(.data$output),
      .by = "sector_name_from"
    )
  weight_total <- small |>
    dplyr::summarise(total = sum(.data$weight), .by = "sector_name_from")
  check(
    weight_total$sector_name_from[
      is.na(weight_total$total) | abs(weight_total$total - 1) > 1e-8
    ],
    "weights don't sum to 1"
  )

  dplyr::bind_rows(
    conversion |>
      dplyr::filter(.data$sector_class == "pref") |>
      dplyr::mutate(
        sector_name_from = .data$sector_name_from,
        sector_class_to = "pref",
        sector_name_to = .data$sector_name,
        weight = 1,
        .keep = "none"
      ),
    small |>
      dplyr::mutate(
        sector_name_from = .data$sector_name_from,
        sector_class_to = "small",
        sector_name_to = .data$sector_name_small,
        weight = .data$weight,
        .keep = "none"
      )
  ) |>
    dplyr::mutate(
      sector_type = "industry",
      sector_class_from = sector_class_pref,
      .before = 1
    )
}
