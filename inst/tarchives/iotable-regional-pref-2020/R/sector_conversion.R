# Correspondence from each prefecture's industry sectors to the national
# sector classification, served by `io_sector_conversion_get(region_class =
# "pref", year = 2020, region = ..., axis = ...)`.
#
# Each prefectural table has one hand-edited CSV file (UTF-8, opens in Excel),
# `sector_conversion/{region}_{sector_class}.csv`, named after the table as in
# `io_table_available` (e.g. `13_tokyo_187.csv` for `region = "13_tokyo"`,
# `sector_class = "187"`). It has one row per industry sector of the table:
#
# - `sector_name_pref`: the sector name in the prefectural table, exactly as
#   in `io_table_get()`.
# - `sector_class_nation`, `sector_name_nation`: the national sector it
#   belongs to, and the national classification of that sector (e.g.
#   `"small"` or `"medium"`). Several prefectural sectors can belong to the
#   same national sector. If a prefectural sector covers several national
#   sectors, write a new name for the merged sector (e.g. "0111_穀類 +
#   0112_いも類"), so that no sector is split. If it has no national
#   counterpart, e.g. Tokyo's head office sector "1000_本社", write `"pref"`
#   and its own name, so that it's kept as it is.
# - `note`: free text, e.g. why a row isn't a plain one-to-one match.
#
# Only industry sectors are covered: value added and final demand sectors
# differ between prefectures (e.g. combined or separate 移輸出) and are kept
# as they are by `econio::io_reclass()`.

sector_conversion_files <- list.files(
  "sector_conversion",
  pattern = "\\.csv$",
  full.names = TRUE
)

target_sector_conversion <- purrr::map(
  sector_conversion_files,
  function(file) {
    # e.g. "13_tokyo_187" -> region "13_tokyo", sector class "187"
    table_name <- tools::file_path_sans_ext(basename(file))
    region <- stringr::str_remove(table_name, "_[^_]+$")
    sector_class_pref <- stringr::str_extract(table_name, "[^_]+$")

    file_target <- paste0("file_sector_conversion_", region)

    # Industry sectors are the same on both axes, so the input and output
    # axes share one CSV file.
    conversion_targets <- purrr::map(c("input", "output"), function(axis) {
      tar_target_raw(
        paste0("sector_conversion_", region, "_", axis, "_ja"),
        rlang::call2(
          "read_sector_conversion",
          file = rlang::sym(file_target),
          sector_class_pref = sector_class_pref
        )
      )
    })

    list(
      tar_target_raw(file_target, file, format = "file"),
      conversion_targets
    )
  }
)

# Read one prefecture's CSV file into the same columns as the national
# `sector_conversion_nation_*_ja` targets.
read_sector_conversion <- function(file, sector_class_pref) {
  conversion <- utils::read.csv(
    file,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    na.strings = character()
  )

  duplicated_names <- unique(
    conversion$sector_name_pref[duplicated(conversion$sector_name_pref)]
  )
  if (length(duplicated_names) > 0) {
    stop(
      file,
      ": each prefectural sector must be listed once, but these aren't: ",
      paste(duplicated_names, collapse = ", ")
    )
  }
  empty_rows <- conversion$sector_class_nation == "" |
    conversion$sector_name_nation == ""
  if (any(empty_rows)) {
    stop(
      file,
      ": these prefectural sectors have no national sector: ",
      paste(conversion$sector_name_pref[empty_rows], collapse = ", ")
    )
  }

  tibble::tibble(
    sector_type = "industry",
    sector_class_from = sector_class_pref,
    sector_name_from = conversion$sector_name_pref,
    sector_class_to = conversion$sector_class_nation,
    sector_name_to = conversion$sector_name_nation
  )
}
