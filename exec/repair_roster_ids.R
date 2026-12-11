# Repair the released season and weekly rosters of past seasons: take player
# IDs from the players data and drop rows that carry another
# player's gsis_id (see apply_players_ids() and drop_misassigned_rows()).
# The daily update rebuilds only the current season, so older files keep what
# their sources gave them when they were built.
#
# NFLVERSE_SEASONS: seasons to repair, e.g. "2019,2023" (default: all)
# NFLVERSE_DRY_RUN: "false" to upload; anything else (or unset) only reports
#   the changes
cli::cli_alert_info("JOB START")
pkgload::load_all()

seasons <- Sys.getenv("NFLVERSE_SEASONS", unset = "")
seasons <- if (nzchar(seasons)) {
  as.integer(strsplit(gsub("\\s", "", seasons), ",")[[1]])
} else {
  1999:nflreadr::most_recent_season(roster = TRUE)
}
# Fail safe: only "false" uploads, also when the variable is unset
dry_run <- !identical(tolower(Sys.getenv("NFLVERSE_DRY_RUN")), "false")
players <- nflreadr::load_players()

# Report the changed values per column and the dropped rows
repair <- function(data, label) {
  data <- dplyr::as_tibble(as.data.frame(data))
  fixed <- apply_players_ids(data, players)
  drop <- misassigned_rows(fixed, players)
  cols <- intersect(
    c("pfr_id", "esb_id", "espn_id", "pff_id", "smart_id", "gsis_it_id"),
    names(data)
  )
  changed <- vapply(cols, function(col) {
    a <- as.character(data[[col]][!drop])
    b <- as.character(fixed[[col]][!drop])
    sum(xor(is.na(a), is.na(b)) | (!is.na(a) & !is.na(b) & a != b))
  }, integer(1))
  changed <- changed[changed > 0]
  if (length(changed) == 0 && !any(drop)) {
    cli::cli_alert_info("{label}: no changes")
    return(NULL)
  }
  cli::cli_alert_info(paste0(
    label, ": ",
    paste(names(changed), changed, collapse = ", "),
    if (any(drop)) paste0(", ", sum(drop), " row(s) dropped") else ""
  ))
  fixed[!drop, , drop = FALSE]
}

for (season in seasons) {
  season_roster <- nflreadr::load_rosters(season)
  new <- repair(season_roster, glue::glue("roster_{season}"))
  if (!is.null(new) && !dry_run) {
    nflversedata::nflverse_save(
      data_frame = new,
      file_name = glue::glue("roster_{season}"),
      nflverse_type = "roster data",
      release_tag = "rosters"
    )
  }

  if (season >= 2002) {
    weekly <- nflreadr::load_rosters_weekly(season)
    new <- repair(weekly, glue::glue("roster_weekly_{season}"))
    if (!is.null(new) && !dry_run) {
      nflversedata::nflverse_save(
        data_frame = new,
        file_name = glue::glue("roster_weekly_{season}"),
        nflverse_type = "weekly roster data",
        release_tag = "weekly_rosters"
      )
    }
  }
}

cli::cli_alert_success("JOB COMPLETE")
