#' Process `load_players()` as root of players dataframe
#'
#' @param players output of `nflreadr::load_players()`
#'
#' @return dataframe of `load_players()` output
load_nflverse_players <- function(players = nflreadr::load_players()) {
  cli::cli_alert_info("Loading `players` data from nflverse")
  df_players <- players |>
    dplyr::select(
      gsis_id,
      full_name = display_name,
      first_name,
      last_name,
      esb_id,
      birth_date,
      college = college_name,
      entry_year = rookie_season,
      rookie_year = rookie_season,
      draft_club = draft_team,
      gsis_it_id = nfl_id,
      smart_id,
      height,
      weight
    ) |>
    dplyr::mutate(
      birth_date = as.Date(birth_date),
      dplyr::across(c(gsis_it_id, smart_id), as.character)
    )

  return(df_players)
}

#' Take player IDs from the nflverse players data
#'
#' The players data are the source of truth for these columns: their ID
#' matching is checked for plausibility on every update (nflverse-players).
#' Roster sources (NGS, Shield, `load_ff_playerids()`) can carry another
#' player's ID, and those values used to stay in the rosters because the
#' players data only filled missing values.
#'
#' Birth dates are left alone: the NFL changes the birth dates of some players
#' between seasons in both directions, so the players data can't settle them.
#'
#' For every row whose `gsis_id` is in the players data, each column takes the
#' players value if there is one. Without one, the roster value of a row with a
#' `gsis_id` is kept unless the players data give it to another player, then it
#' is removed. It is also removed if the roster gives it to more than one
#' `gsis_id` (e.g. NGS gave the 2018 Saints players Trevor Darling and Josh
#' Smith the same `gsis_it_id`, #94): nothing tells which player it belongs to.
#' Rows without `gsis_id` are left as they are.
#'
#' @param roster weekly or season roster data
#' @param players output of `nflreadr::load_players()`
#'
#' @return `roster` with the same columns and column types
apply_players_ids <- function(roster, players = nflreadr::load_players()) {
  # roster column = players column
  cols <- c(
    pfr_id = "pfr_id",
    esb_id = "esb_id",
    espn_id = "espn_id",
    pff_id = "pff_id",
    smart_id = "smart_id",
    gsis_it_id = "nfl_id"
  )
  cols <- cols[names(cols) %in% names(roster)]
  if (!"gsis_id" %in% names(roster) || length(cols) == 0) return(roster)

  players <- as.data.frame(players)
  players <- players[!is.na(players$gsis_id), c("gsis_id", unname(cols))]
  idx <- match(roster$gsis_id, players$gsis_id)
  known <- !is.na(idx)

  for (col in names(cols)) {
    target <- roster[[col]]
    as_type <- function(x) {
      if (is.integer(target)) return(as.integer(x))
      if (is.numeric(target)) return(as.numeric(x))
      as.character(x)
    }
    from_players <- as_type(players[[cols[[col]]]])
    value <- from_players[idx]

    # Players data have a value: use it
    use <- known & !is.na(value)
    # No value, but the roster value belongs to another player: remove it
    owner <- players$gsis_id[match(as.character(target), as.character(from_players))]
    clear <- !is.na(roster$gsis_id) & is.na(value) & !is.na(target) &
      !is.na(owner) & owner != roster$gsis_id

    target[use] <- value[use]
    target[clear] <- NA

    # A roster value the players data don't settle that is on more than one
    # gsis_id: remove it from all of them. Some sources use "" for missing
    # values, that's no shared ID.
    has_id <- !is.na(roster$gsis_id) & !is.na(target) &
      as.character(target) != ""
    shared <- tapply(
      roster$gsis_id[has_id],
      as.character(target[has_id]),
      function(x) length(unique(x)) > 1
    )
    ambiguous <- has_id & !use &
      as.character(target) %in% names(shared)[shared]
    target[ambiguous] <- NA

    roster[[col]] <- target
  }
  roster
}

#' Drop rows that carry another player's `gsis_id`
#'
#' A source can list a player under the `gsis_id` of someone else who has his
#' own row in the same roster (e.g. a 2019 NYG "Isaiah Searight" row with the
#' `gsis_id` and bio of Quinnen Williams). Such a row is dropped if its name
#' isn't the players data's name for the `gsis_id`, while another row of the
#' same season (and week) with that `gsis_id` has that name.
#'
#' @param roster weekly or season roster data
#' @param players output of `nflreadr::load_players()`
#'
#' @return `roster` without those rows
drop_misassigned_rows <- function(roster, players = nflreadr::load_players()) {
  drop <- misassigned_rows(roster, players)
  if (any(drop)) {
    cli::cli_alert_info(
      "Dropping {sum(drop)} row{?s} with another player's gsis_id"
    )
  }
  roster[!drop, , drop = FALSE]
}

#' @rdname drop_misassigned_rows
#' @return `misassigned_rows()`: a logical vector, `TRUE` for the rows to drop
misassigned_rows <- function(roster, players = nflreadr::load_players()) {
  if (!all(c("gsis_id", "full_name") %in% names(roster))) {
    return(rep(FALSE, nrow(roster)))
  }
  players <- as.data.frame(players)
  name <- players$display_name[match(roster$gsis_id, players$gsis_id)]
  keys <- intersect(c("season", "week"), names(roster))
  group <- do.call(
    paste,
    c(as.list(as.data.frame(roster)[c(keys, "gsis_id")]), sep = "|")
  )
  matches <- !is.na(name) & !is.na(roster$full_name) & roster$full_name == name
  !is.na(name) & !is.na(roster$full_name) & !matches &
    group %in% group[matches]
}
