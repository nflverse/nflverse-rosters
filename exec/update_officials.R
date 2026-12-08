# Officials of all games since 2001, extracted from the stored gbs in the
# private nflapi release (updated by nflverse-pbp).
#
# Every spelling of a name has a stored ID in `exec/officials_ids.csv`: new
# spellings get the next free number `OFF####`, in the order of their first
# game. An ID identifies a spelling, not a checked person. To merge two
# spellings, set `official_id` of one to the other ID and move its old ID to
# `retired_id`. Retired IDs are never given out again.
#
# This script writes the ID table and `build/officials.rds`. The workflow
# commits the table before it uploads the data, so every published ID is
# stored.

ids_file <- "exec/officials_ids.csv"
seasons <- 2001:nflreadr::most_recent_season()

cli::cli_progress_step(
  "Extracting officials of seasons {min(seasons)}-{max(seasons)}"
)
# One season at a time keeps only one season of texts in memory
officials <- purrr::map(seasons, \(season) {
  nflapi::nflapi_gbs_officials(nflapi::nflapi_gbs_stored(season))
}) |>
  dplyr::bind_rows()
if (nrow(officials) == 0) {
  cli::cli_abort("Found no officials. Won't upload.")
}

games <- nflreadr::load_schedules(seasons) |>
  dplyr::select(game_id, season, game_type, week, gameday, gametime)
unknown <- setdiff(officials$game_id, games$game_id)
if (length(unknown) > 0) {
  cli::cli_abort(
    "{length(unknown)} game{?s} {?is/are} missing in the schedule: {unknown}."
  )
}

# Earliest game first, then the order of the source
officials <- officials |>
  dplyr::mutate(source_order = dplyr::row_number(), .by = game_id) |>
  dplyr::left_join(games, by = "game_id") |>
  dplyr::arrange(gameday, gametime, game_id, source_order)

ids <- if (file.exists(ids_file)) {
  readr::read_csv(ids_file, col_types = "ccc")
} else {
  dplyr::tibble(
    official_name = character(),
    official_id = character(),
    retired_id = character()
  )
}
id_pattern <- "^OFF[0-9]{4,}$"
if (
  anyDuplicated(ids$official_name) > 0 ||
    anyNA(ids$official_name) ||
    !all(stringr::str_detect(ids$official_id, id_pattern)) ||
    !all(stringr::str_detect(stats::na.omit(ids$retired_id), id_pattern))
) {
  cli::cli_abort(
    "{.file {ids_file}} needs unique names and IDs like {.val OFF0001}."
  )
}

new_names <- officials |>
  dplyr::filter(!is.na(official_name)) |>
  dplyr::distinct(official_name) |>
  dplyr::anti_join(ids, by = "official_name")
if (nrow(new_names) > 0) {
  used <- c(ids$official_id, ids$retired_id) |>
    stringr::str_remove("^OFF") |>
    as.integer()
  first <- max(used, 0L, na.rm = TRUE) + 1L
  new_ids <- new_names |>
    dplyr::mutate(
      official_id = sprintf("OFF%04d", first + dplyr::row_number() - 1L),
      retired_id = NA_character_
    )
  ids <- dplyr::bind_rows(ids, new_ids)
  readr::write_csv(ids, ids_file, na = "")
}
cli::cli_inform("{nrow(new_names)} new name{?s}.")

officials <- officials |>
  dplyr::left_join(
    dplyr::select(ids, official_name, official_id),
    by = "official_name"
  ) |>
  dplyr::transmute(
    game_id,
    official_name,
    position,
    jersey_number,
    official_id,
    season,
    season_type = dplyr::if_else(game_type == "REG", "REG", "POST"),
    week
  )

dir.create("build", showWarnings = FALSE)
saveRDS(officials, "build/officials.rds")
cli::cli_inform(
  "{nrow(officials)} officials in {dplyr::n_distinct(officials$game_id)} games."
)
