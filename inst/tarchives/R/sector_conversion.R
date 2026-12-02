# Correspondence from each prefecture's sectors to the national small sectors
# (統合小分類) of the same year, served by
# `io_sector_conversion_get(region_class = "pref", year = ..., region = ...,
# axis = ...)`. It's the basis for apportioning prefectural sectors to national
# sectors downstream; the weights for that are estimated outside this package.
# A prefectural pipeline declares its targets with
# `sector_conversion_targets(year)`.
#
# All sectors except totals are covered: industry, value added, final demand,
# export, and import. Each prefectural table has one hand-edited CSV file
# (UTF-8, opens in Excel), `sector_conversion/{region}_{sector_class}.csv` in
# the pipeline directory, named after the table as in `io_table_available`
# (e.g. `13_tokyo_187.csv`). Its columns are `sector_name_pref`,
# `sector_class_nation`, and `sector_name_nation`, with one row per pair of a
# prefectural sector and a national sector of any class (`"basic"`, `"small"`,
# `"medium"`, or `"large"`) that it covers.
#
# A prefectural sector without rows must have exactly the name of a national
# sector (code included), and is matched to it. Sectors with no national
# counterpart are listed once, at their finest level, in
# `sector_conversion/pref.csv` (columns `sector_type` and `sector_name`), e.g.
# 移出, （控除）移入, and Tokyo's 本社. A prefectural sector maps to them with
# `sector_class_nation = "pref"`.
#
# National sectors are expanded to their small sectors, giving one row per
# pair of a prefectural sector and a small sector (or a `pref.csv` sector).
# The pairs form blocks: prefectural sectors that share any small sector map
# to exactly the same small sectors, so each block pairs every prefectural
# sector in it with every small sector in it. A block may be one prefectural
# sector and one small sector, several prefectural sectors and one small
# sector, one prefectural sector and several small sectors, or several of
# both (e.g. Miyagi's 米 and 耕種農業（米を除く）, which share 0111 穀類, both
# map to 0111-0116). A small sector belongs to the block of the prefectural
# sectors that contain any of it, even a part, so that none is left out.
#
# Apart from industries, every national small sector and `pref.csv` sector of
# the types in a table must be covered. The only exceptions are national
# sectors that a prefecture did not set up at all (e.g. 調整項 in Miyagi's 2011
# table), listed in `sector_conversion/absent.csv` (columns `region`,
# `sector_class_nation`, and `sector_name_nation`). It is never for content
# absorbed into another prefectural sector, which forms a block with it.

# Targets of the national sector conversion of `year`, and of the
# correspondence of each prefectural table with a CSV file.
sector_conversion_targets <- function(year) {
  files <- fs::dir_ls("sector_conversion", glob = "*.csv")
  files <- files[!fs::path_file(files) %in% c("pref.csv", "absent.csv")]

  list(
    purrr::map(c("input", "output"), function(axis) {
      econiodatajp::io_sector_conversion_target_raw(
        stringr::str_c("sector_conversion_nation_", axis),
        region_class = "nation",
        year = year,
        axis = axis
      )
    }),
    # Both axes, as some sectors are on one axis only (e.g. scrap on rows,
    # final demand on columns).
    tar_target_raw(
      "sector_conversion_nation",
      quote(dplyr::bind_rows(
        sector_conversion_nation_input,
        sector_conversion_nation_output
      ))
    ),
    tar_target_raw(
      "file_sector_conversion_pref",
      "sector_conversion/pref.csv",
      format = "file"
    ),
    tar_target_raw(
      "file_sector_conversion_absent",
      "sector_conversion/absent.csv",
      format = "file"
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
            file_pref = quote(file_sector_conversion_pref),
            file_absent = quote(file_sector_conversion_absent),
            region = region,
            iotable = iotable,
            axis = axis,
            sector_class_pref = sector_class_pref,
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

# Build the correspondence from the sectors on one axis of a prefectural table
# to the national small sectors.
read_sector_conversion <- function(
  file,
  file_pref,
  file_absent,
  region,
  iotable,
  axis,
  sector_class_pref,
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
  read_csv <- function(file) {
    utils::read.csv(
      file,
      colClasses = "character",
      fileEncoding = "UTF-8-BOM",
      na.strings = character()
    )
  }
  is_total <- function(sector_type) stringr::str_detect(sector_type, "total$")

  # National sectors of every class, each with its type and the small sectors
  # it covers. Totals are left out.
  basic <- sector_conversion_nation |>
    dplyr::mutate(sector_type = as.character(.data$sector_type)) |>
    dplyr::filter(
      !is_total(.data$sector_type),
      .data$sector_class_from == "basic"
    )
  nation <- dplyr::inner_join(
    basic |>
      dplyr::select(
        "sector_type",
        "sector_name_from",
        sector_class = "sector_class_to",
        sector_name = "sector_name_to"
      ),
    basic |>
      dplyr::filter(.data$sector_class_to == "small") |>
      dplyr::select("sector_name_from", sector_name_to = "sector_name_to"),
    by = "sector_name_from"
  ) |>
    dplyr::distinct(
      .data$sector_type,
      .data$sector_class,
      .data$sector_name,
      .data$sector_name_to
    )

  # Sectors with no national counterpart, at their finest level.
  pref <- read_csv(file_pref)

  # National sectors that this prefecture did not set up, as small sectors.
  absent <- read_csv(file_absent) |>
    dplyr::filter(.data$region == .env$region) |>
    dplyr::select(
      sector_class = "sector_class_nation",
      sector_name = "sector_name_nation"
    )
  unknown_absent <- absent |>
    dplyr::anti_join(nation, by = c("sector_class", "sector_name"))
  check(
    stringr::str_c(
      unknown_absent$sector_class,
      " ",
      unknown_absent$sector_name
    ),
    "absent.csv rows not national sectors of the given class"
  )
  absent <- dplyr::semi_join(
    nation,
    absent,
    by = c("sector_class", "sector_name")
  )$sector_name_to

  # Sectors of the table, on this axis and on either axis. Totals are left
  # out.
  table_sectors <- function(axis) {
    sector <- dimnames(iotable)[[axis]]$sector
    tibble::tibble(
      sector_type = as.character(econio::io_sector_type(sector)),
      sector_name_from = as.character(econio::io_sector_name(sector))
    ) |>
      dplyr::filter(!is_total(.data$sector_type))
  }
  sectors <- table_sectors(axis)
  table_names <- c(
    table_sectors("input")$sector_name_from,
    table_sectors("output")$sector_name_from
  )

  # 1. Read the CSV file.
  conversion <- read_csv(file) |>
    dplyr::rename(
      sector_name_from = "sector_name_pref",
      sector_class = "sector_class_nation",
      sector_name = "sector_name_nation"
    ) |>
    dplyr::distinct()
  check(
    setdiff(conversion$sector_name_from, table_names),
    "not sectors of the table"
  )
  # Only the rows of the sectors on this axis. A name on both axes with
  # different types (e.g. Hokkaido's 2015 家計外消費支出, which has no code) is
  # told apart by the type of the sector it maps to.
  other_sectors <- table_sectors(setdiff(c("input", "output"), axis)) |>
    dplyr::anti_join(sectors, by = c("sector_type", "sector_name_from"))
  target_types <- dplyr::bind_rows(
    dplyr::distinct(
      nation,
      .data$sector_type,
      .data$sector_class,
      .data$sector_name
    ),
    dplyr::mutate(pref, sector_class = "pref")
  )
  conversion <- conversion |>
    dplyr::filter(.data$sector_name_from %in% sectors$sector_name_from) |>
    dplyr::left_join(target_types, by = c("sector_class", "sector_name")) |>
    dplyr::anti_join(
      other_sectors,
      by = c("sector_name_from", "sector_type")
    ) |>
    dplyr::select(!"sector_type")
  pref_rows <- conversion$sector_class == "pref"
  unknown_nation <- conversion[!pref_rows, ] |>
    dplyr::anti_join(nation, by = c("sector_class", "sector_name"))
  check(
    stringr::str_c(
      unknown_nation$sector_class,
      " ",
      unknown_nation$sector_name
    ),
    "not national sectors of the given class"
  )
  check(
    setdiff(conversion$sector_name[pref_rows], pref$sector_name),
    "\"pref\" rows must name a sector of pref.csv"
  )

  # 2. Add sectors without rows, matched to the national sector of exactly the
  # same name.
  automatic <- sectors |>
    dplyr::filter(!.data$sector_name_from %in% conversion$sector_name_from) |>
    dplyr::select("sector_name_from") |>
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
    dplyr::inner_join(sectors, by = "sector_name_from")

  # 3. Expand national sectors to their small sectors; "pref" rows map to
  # their pref.csv sector.
  targets <- dplyr::bind_rows(
    conversion |>
      dplyr::filter(.data$sector_class == "pref") |>
      dplyr::inner_join(
        pref |> dplyr::rename(sector_type_to = "sector_type"),
        by = "sector_name"
      ) |>
      dplyr::mutate(
        sector_class_to = "pref",
        sector_name_to = .data$sector_name
      ),
    conversion |>
      dplyr::inner_join(
        nation |> dplyr::rename(sector_type_to = "sector_type"),
        by = c("sector_class", "sector_name"),
        # Blocks pair several prefectural sectors with several small sectors.
        relationship = "many-to-many"
      ) |>
      dplyr::mutate(sector_class_to = "small")
  ) |>
    dplyr::distinct(
      .data$sector_type,
      .data$sector_name_from,
      .data$sector_type_to,
      .data$sector_class_to,
      .data$sector_name_to
    )

  # Each sector maps to sectors of its own type.
  mistyped <- targets |>
    dplyr::filter(.data$sector_type != .data$sector_type_to)
  check(
    stringr::str_c(mistyped$sector_name_from, " -> ", mistyped$sector_name_to),
    "sectors map to sectors of another type"
  )
  # The pairs form blocks: prefectural sectors that share any small sector
  # map to exactly the same small sectors, so that apportioning them is
  # well-defined.
  crossing <- targets |>
    dplyr::mutate(
      sectors_to = stringr::str_flatten(
        sort(.data$sector_name_to),
        collapse = ", "
      ),
      .by = "sector_name_from"
    ) |>
    dplyr::filter(
      dplyr::n_distinct(.data$sectors_to) > 1,
      .by = "sector_name_to"
    )
  check(
    stringr::str_c(crossing$sector_name_from, " -> ", crossing$sector_name_to),
    "sectors sharing a small sector must map to exactly the same small sectors"
  )
  # Apart from industries, every national and pref.csv sector of the types in
  # the table is covered, or the reclassified table would lose them silently,
  # except the sectors the prefecture did not set up.
  types <- setdiff(unique(sectors$sector_type), "industry")
  required <- c(
    nation$sector_name_to[nation$sector_type %in% types],
    pref$sector_name[pref$sector_type %in% types]
  )
  check(
    setdiff(required, c(targets$sector_name_to, absent)),
    "national or pref.csv sectors not covered, nor listed in absent.csv"
  )
  check(
    intersect(absent, targets$sector_name_to),
    "sectors listed in absent.csv but covered"
  )

  targets |>
    dplyr::mutate(
      sector_type = .data$sector_type,
      sector_class_from = sector_class_pref,
      sector_name_from = .data$sector_name_from,
      sector_class_to = .data$sector_class_to,
      sector_name_to = .data$sector_name_to,
      .keep = "none"
    )
}
