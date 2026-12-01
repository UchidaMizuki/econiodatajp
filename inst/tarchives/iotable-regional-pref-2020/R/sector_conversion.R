# Correspondence from each prefecture's industry sectors to the national small
# sectors (統合小分類), served by `io_sector_conversion_get(region_class =
# "pref", year = 2020, region = ..., axis = ...)` and usable directly as
# `econio::io_reclass()` data.
#
# Each prefectural table has one hand-edited CSV file (UTF-8, opens in Excel),
# `sector_conversion/{region}_{sector_class}_{national class}.csv`, e.g.
# `13_tokyo_187_small.csv` for the table with `region = "13_tokyo"` and
# `sector_class = "187"`, whose sectors are compared with the national
# "small" sectors. Its columns are `sector_name_pref`, `sector_class_nation`,
# and `sector_name_nation`, with one row per pair of a prefectural sector and
# a national sector of any class (`"basic"`, `"small"`, `"medium"`, or
# `"large"`) that it covers.
#
# A prefectural sector without rows is matched automatically when its name
# without the code is the name of exactly one national sector of the class in
# the file name. A sector with no national counterpart, e.g. Tokyo's
# "1000_本社", is listed with `sector_class_nation = "pref"` and its own name,
# so that it's kept as it is.
#
# National sectors are expanded to their small sectors, and a prefectural
# sector covering several small sectors is split by their national output.
# Only industry sectors are covered: value added and final demand sectors are
# kept as they are by `econio::io_reclass()`.

sector_conversion_files <- list.files(
  "sector_conversion",
  pattern = "\\.csv$",
  full.names = TRUE
)

target_sector_conversion <- list(
  econiodatajp::io_table_target(
    iotable_nation_small,
    region_class = "nation",
    year = 2020,
    sector_class = "small"
  ),
  econiodatajp::io_sector_conversion_target(
    sector_conversion_nation,
    region_class = "nation",
    year = 2020,
    axis = "input"
  ),
  purrr::map(sector_conversion_files, function(file) {
    # e.g. "13_tokyo_187_small.csv" -> "13_tokyo", "187", "small"
    file_name <- stringr::str_match(
      basename(file),
      "^(.+)_([^_]+)_([^_]+)\\.csv$"
    )
    region <- file_name[, 2]
    sector_class_pref <- file_name[, 3]
    sector_class_nation <- file_name[, 4]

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
          sector_class_nation = sector_class_nation,
          iotable_nation_small = quote(iotable_nation_small),
          sector_conversion_nation = quote(sector_conversion_nation)
        )
      )
    })

    list(
      tar_target_raw(file_target, file, format = "file"),
      conversion_targets
    )
  })
)

# Build the conversion of the industry sectors on one axis of a prefectural
# table to the national small sectors, with weights that sum to 1 for each
# prefectural sector.
read_sector_conversion <- function(
  file,
  iotable,
  axis,
  sector_class_pref,
  sector_class_nation,
  iotable_nation_small,
  sector_conversion_nation
) {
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
    )

  sector <- dimnames(iotable)[[axis]]$sector
  sector_names <- econio::io_sector_name(sector)[
    econio::io_sector_type(sector) == "industry"
  ]

  unknown_names <- setdiff(
    conversion$sector_name_from,
    c(
      econio::io_sector_name(dimnames(iotable)$input$sector),
      econio::io_sector_name(dimnames(iotable)$output$sector)
    )
  )
  if (length(unknown_names) > 0) {
    stop(
      file,
      ": not in the table: ",
      stringr::str_flatten_comma(unknown_names)
    )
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

  # Sectors without rows: the national sector of the same name without the code.
  name_only <- function(x) stringr::str_remove(x, "^[^_]*_")
  candidates <- nation |>
    dplyr::filter(.data$sector_class == sector_class_nation) |>
    dplyr::distinct(.data$sector_class, .data$sector_name) |>
    dplyr::mutate(name = name_only(.data$sector_name)) |>
    dplyr::filter(!vctrs::vec_duplicate_detect(.data$name))
  automatic <- tibble::tibble(
    sector_name_from = setdiff(sector_names, conversion$sector_name_from)
  ) |>
    dplyr::mutate(name = name_only(.data$sector_name_from)) |>
    dplyr::left_join(candidates, by = "name") |>
    dplyr::select(!"name")
  unmatched <- automatic$sector_name_from[is.na(automatic$sector_name)]
  if (length(unmatched) > 0) {
    stop(
      file,
      ": no national sector for: ",
      stringr::str_flatten_comma(unmatched)
    )
  }

  conversion <- dplyr::bind_rows(conversion, automatic) |>
    dplyr::filter(.data$sector_name_from %in% sector_names)

  small <- conversion |>
    dplyr::filter(.data$sector_class != "pref") |>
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
  if (nrow(shared) > 0) {
    stop(
      file,
      ": sectors split over small sectors share them with other sectors: ",
      stringr::str_flatten_comma(stringr::str_c(
        shared$sector_name_from,
        " -> ",
        shared$sector_name_small
      ))
    )
  }

  output_small <- tibble::as_tibble(
    econio::io_total_output(iotable_nation_small)
  )
  output_small <- tibble::tibble(
    sector_name_small = econio::io_sector_name(output_small$input$sector),
    output = output_small$.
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
      dplyr::left_join(output_small, by = "sector_name_small") |>
      dplyr::mutate(
        sector_class_to = "small",
        sector_name_to = .data$sector_name_small,
        weight = .data$output / sum(.data$output),
        .by = "sector_name_from",
        .keep = "none"
      )
  ) |>
    dplyr::mutate(
      sector_type = "industry",
      sector_class_from = sector_class_pref,
      .before = 1
    )
}
