convert_weekly_to_season_rosters <- function(weekly_rosters) {
  # Players without a gsis_id would all fall into one group and only the
  # rows of that group's latest week would survive. A player can also miss
  # the gsis_id in some weeks only. So first take the gsis_id from the
  # player's other rows (matched by gsis_it_id or esb_id), then fall back
  # to gsis_it_id or esb_id themselves.
  player_key <- dplyr::na_if(as.character(weekly_rosters$gsis_id), "")
  for (col in intersect(c("gsis_it_id", "esb_id"), names(weekly_rosters))) {
    other_id <- dplyr::na_if(as.character(weekly_rosters[[col]]), "")
    known <- !is.na(player_key) & !is.na(other_id)
    lookup <- player_key[known][!duplicated(other_id[known])]
    names(lookup) <- other_id[known][!duplicated(other_id[known])]
    player_key <- dplyr::coalesce(player_key, unname(lookup[other_id]))
  }
  for (col in intersect(c("gsis_it_id", "esb_id"), names(weekly_rosters))) {
    other_id <- dplyr::na_if(as.character(weekly_rosters[[col]]), "")
    player_key <- dplyr::coalesce(
      player_key,
      ifelse(is.na(other_id), NA_character_, paste0(col, ":", other_id))
    )
  }

  roster <- weekly_rosters |>
    dplyr::mutate(.player_key = player_key) |>
    dplyr::group_by(season, week, .player_key) |>
    dplyr::mutate(group_id = dplyr::cur_group_id()) |>
    dplyr::ungroup() |>
    dplyr::group_by(season, .player_key) |>
    dplyr::filter(group_id == max(group_id)) |>
    dplyr::ungroup() |>
    dplyr::select(-c(.player_key, group_id)) |>
    dplyr::mutate(season = as.integer(season), week = as.integer(week))
  return(roster)
}
