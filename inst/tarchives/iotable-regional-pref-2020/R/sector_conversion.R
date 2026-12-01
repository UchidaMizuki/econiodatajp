# Correspondence from each prefecture's industry sectors to the national
# sector classification, served by `io_sector_conversion_get(region_class =
# "pref", year = 2020, region = ..., axis = ...)`.
#
# Each prefecture has one hand-edited CSV file, `sector_conversion/{region}.csv`
# (UTF-8, opens in Excel), with one row per industry sector of its table:
#
# - `sector_name_pref`: the sector name in the prefectural table, exactly as
#   in `io_table_get()`.
# - `sector_name_nation`: the national sector it belongs to, at the national
#   classification in `sector_conversion_pref` below. Several prefectural
#   sectors can belong to the same national sector. If a prefectural sector
#   covers several national sectors, write a new name for the merged sector
#   (e.g. "0111_穀類 + 0112_いも類"), so that no sector is split. If it has no
#   national counterpart, e.g. Tokyo's head office sector "1000_本社", write
#   its own name, so that it's kept as it is.
# - `note`: free text, e.g. why a row isn't a plain one-to-one match.
#
# Only industry sectors are covered: value added and final demand sectors
# differ between prefectures (e.g. combined or separate 移輸出) and are kept
# as they are by `econio::io_reclass()`.

# One row per prefecture with a CSV file: the sector classification of its
# table (as in `io_table_available`) and the national classification its
# sectors are matched to.
sector_conversion_pref <- tibble::tribble(
  ~region        , ~sector_class_pref , ~sector_class_nation ,
  "11_saitama"   , "183"              , "small"              ,
  "12_chiba"     , "108"              , "medium"             ,
  "13_tokyo"     , "187"              , "small"              ,
  "14_kanagawa"  , "188"              , "small"              ,
  "15_niigata"   , "182"              , "small"              ,
  "16_toyama"    , "175"              , "small"              ,
  "17_ishikawa"  , "188"              , "small"              ,
  "18_fukui"     , "97"               , "medium"             ,
  "19_yamanashi" , "188"              , "small"              ,
  "21_gifu"      , "188"              , "small"              ,
  "22_shizuoka"  , "188"              , "small"              ,
  "24_mie"       , "186"              , "small"              ,
  "25_shiga"     , "108"              , "medium"             ,
  "26_kyoto"     , "106"              , "medium"             ,
  "27_osaka"     , "108"              , "medium"             ,
  "30_wakayama"  , "108"              , "medium"             ,
  "32_shimane"   , "39"               , "large"              ,
  "33_okayama"   , "188"              , "small"              ,
  "34_hiroshima" , "108"              , "medium"             ,
  "35_yamaguchi" , "108"              , "medium"             ,
  "38_ehime"     , "188"              , "small"              ,
  "40_fukuoka"   , "107"              , "medium"             ,
  "41_saga"      , "108"              , "medium"             ,
  "42_nagasaki"  , "108"              , "medium"             ,
  "45_miyazaki"  , "108"              , "medium"             ,
  "46_kagoshima" , "104"              , "medium"             ,
)

target_sector_conversion <- purrr::pmap(
  sector_conversion_pref,
  function(region, sector_class_pref, sector_class_nation) {
    file_target <- paste0("file_sector_conversion_", region)
    file_command <- file.path("sector_conversion", paste0(region, ".csv"))

    # Industry sectors are the same on both axes, so the input and output
    # axes share one CSV file.
    conversion_targets <- purrr::map(c("input", "output"), function(axis) {
      tar_target_raw(
        paste0("sector_conversion_", region, "_", axis, "_ja"),
        rlang::call2(
          "read_sector_conversion",
          file = rlang::sym(file_target),
          sector_class_pref = sector_class_pref,
          sector_class_nation = sector_class_nation
        )
      )
    })

    list(
      tar_target_raw(file_target, file_command, format = "file"),
      conversion_targets
    )
  }
)

# Read one prefecture's CSV file into the same columns as the national
# `sector_conversion_nation_*_ja` targets.
read_sector_conversion <- function(
  file,
  sector_class_pref,
  sector_class_nation
) {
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
  empty_names <- conversion$sector_name_pref[
    conversion$sector_name_nation == ""
  ]
  if (length(empty_names) > 0) {
    stop(
      file,
      ": these prefectural sectors have no national sector: ",
      paste(empty_names, collapse = ", ")
    )
  }

  tibble::tibble(
    sector_type = "industry",
    sector_class_from = sector_class_pref,
    sector_name_from = conversion$sector_name_pref,
    sector_class_to = sector_class_nation,
    sector_name_to = conversion$sector_name_nation
  )
}
