#' Build weekly rosters from NGS API
#'
#' @param season integer: season to build
#' @return dataframe of weekly rosters
build_rosters_weekly_ngsapi <- function(season) {
  cli::cli_alert_info("Using NGS API to obtain weekly roster information, scraping teams and weeks for {season}")

  teams <-
    try(ngsscrapR::scrape_teams(season) |> dplyr::filter(!is.na(division_id)))

  if (inherits(teams, "try-error")) {
    cli::cli_alert_warning("Could not pull teams from NGS for {season}. Trying previous season.")
    teams_prev <-
      try(ngsscrapR::scrape_teams(season - 1) |> dplyr::filter(!is.na(division_id)))
    if (inherits(teams_prev, "try-error")) {
      cli::cli_abort("Could not pull teams from NGS for either {season} or {season-1}. Aborting.")
    }
    teams <- teams_prev
  }

  weeks <-
    purrr::map_dfr(c("REG", "POST"), ~ ngsscrapR::scrape_schedule(season, .x)) |>
    dplyr::group_by(week, game_type) |>
    dplyr::summarise(.groups = "drop")

  team_week_pair <- teams |>
    dplyr::select(team_id) |>
    dplyr::mutate(join = 1) |>
    dplyr::left_join(weeks |>
                       dplyr::mutate(join = 1), by = c("join")) |>
    dplyr::select(-c(join)) |>
    dplyr::rename(teamId = team_id, seasonType = game_type) |>
    dplyr::mutate(
      season = !!season,
      seasonType = dplyr::case_when(seasonType != "REG" ~ "POST", T ~ seasonType)
    )
  cli::cli_alert_info("Scraping rosters for {season}...")
  scrape_rosters <- function() {
    p <- progressr::progressor(along = 1:nrow(team_week_pair))
    weekly_rosters <-
      purrr::pmap_dfr(
        list(
          team_week_pair$teamId,
          team_week_pair$season,
          team_week_pair$seasonType,
          team_week_pair$week
        ),
        \(w, x, y, z) {
          roster <- ngsscrapR::scrape_roster(w, x, y, z)
          p()
          return(roster)
        }
      )
  }

  progressr::with_progress({
    weekly_rosters <- scrape_rosters()

    if (nrow(weekly_rosters) == 0) {
      # if season roster is missing, patch with current roster and leave weeks null
      season_rosters <-
        ngsscrapR::scrape_current_roster(teamId = "ALL", season = season)
      weekly_rosters <- weekly_rosters |>
        dplyr::bind_rows(season_rosters)
    }

    weekly_rosters <- weekly_rosters |>
      dplyr::mutate(years_exp = as.integer(season) - as.integer(entry_year)) |>
      dplyr::rename(
        position = position_group,
        depth_chart_position = position,
        game_type = season_type
      ) |>
      dplyr::group_by(game_type) |>
      dplyr::mutate(week = dplyr::dense_rank(week)) |> # fixing some weirdness where we skip a week
      dplyr::ungroup() |>
      dplyr::mutate(
        game_type = dplyr::case_when(
          game_type == "POST" & week == 1 ~ "WC",
          game_type == "POST" &
            week == 2 ~ "DIV",
          game_type == "POST" &
            week == 3 ~ "CON",
          game_type == "POST" &
            week == 4 ~ "SB",
          T ~ game_type
        ),
        week = dplyr::case_when(
          game_type %in% c("WC", "DIV", "CON", "SB") ~ week + max(week[game_type == "REG"]),
          T ~ week
        ),
      )
    weekly_rosters[["birth_date"]] <-
      NULL # sometimes ngsscrapR::scrape_rosters() returns this, sometimes it doesn't
  })

  weekly_rosters <- clean_ngs_roster_records(weekly_rosters)

  return(weekly_rosters)
}

#' Clean known data problems in NGS roster records
#'
#' 1. NGS returns missing IDs as empty strings. They are converted to `NA`
#'    so that the fallback joins on `gsis_it_id` work.
#' 2. NGS sometimes attaches another player's `smart_id` to a record. A
#'    `smart_id` encodes the player's `esb_id`, so a `smart_id` that does not
#'    match the `esb_id` is dropped.
#' 3. NGS sometimes attaches another player's `display_name` to a record. If
#'    the `display_name` contains neither the first, football nor last name,
#'    it is rebuilt from football (or first) name and last name.
#'
#' @param roster dataframe of NGS roster records
#' @return cleaned dataframe
clean_ngs_roster_records <- function(roster) {
  id_cols <- c("gsis_id", "gsis_it_id", "esb_id", "smart_id")
  roster <- roster |>
    dplyr::mutate(dplyr::across(
      dplyr::any_of(id_cols) & dplyr::where(is.character),
      ~ dplyr::na_if(stringr::str_trim(.x), "")
    ))

  if (all(c("smart_id", "esb_id") %in% names(roster))) {
    bad_smart <- !is.na(roster$smart_id) &
      !is.na(roster$esb_id) &
      !smart_id_matches_esb_id(roster$smart_id, roster$esb_id)
    if (any(bad_smart)) {
      cli::cli_alert_warning(
        "Dropping {sum(bad_smart)} NGS smart_id{?s} that do{?es/} not match the esb_id: {.val {unique(roster$esb_id[bad_smart])}}"
      )
      roster$smart_id[bad_smart] <- NA_character_
    }
  }

  if (all(c("display_name", "first_name", "last_name") %in% names(roster))) {
    football_name <- if ("football_name" %in% names(roster)) roster$football_name else NA_character_
    contains <- function(x, pattern) {
      !is.na(pattern) & nzchar(pattern) &
        stringr::str_detect(tolower(x), stringr::fixed(tolower(dplyr::coalesce(pattern, ""))))
    }
    bad_name <- !is.na(roster$display_name) &
      !is.na(roster$last_name) &
      !contains(roster$display_name, roster$last_name) &
      !contains(roster$display_name, roster$first_name) &
      !contains(roster$display_name, football_name)
    if (any(bad_name)) {
      new_name <- paste(
        dplyr::coalesce(football_name, roster$first_name),
        roster$last_name
      )[bad_name]
      cli::cli_alert_warning(
        "Rebuilding {sum(bad_name)} NGS display_name{?s} that do{?es/} not match first/last name: {.val {unique(paste(roster$display_name[bad_name], '->', new_name))}}"
      )
      roster$display_name[bad_name] <- new_name
    }
  }

  roster
}

#' Check whether a smart_id belongs to an esb_id
#'
#' The first 18 characters of a smart_id encode the esb_id: "3200", the hex
#' codes of the three letters, then the six digits, e.g. esb_id "BAR591037"
#' gives "32004241-5259-1037".
#'
#' @param smart_id,esb_id character vectors
#' @return logical vector, `NA` where the esb_id has an unexpected format
smart_id_matches_esb_id <- function(smart_id, esb_id) {
  ok <- !is.na(esb_id) & grepl("^[A-Z]{3}[0-9]{6}$", esb_id)
  hex <- function(i) {
    ch <- substr(ifelse(ok, esb_id, "AAA000000"), i, i)
    sprintf("%02x", vapply(ch, utf8ToInt, integer(1), USE.NAMES = FALSE))
  }
  expected <- paste0(
    "3200", hex(1), hex(2), "-",
    hex(3), substr(esb_id, 4, 5), "-",
    substr(esb_id, 6, 9)
  )
  out <- tolower(substr(smart_id, 1, 18)) == expected
  out[!ok] <- NA
  out
}
