# Build and release the season and weekly rosters.
#
# NFLVERSE_SEASONS: seasons to build, e.g. "2019,2023" (default: the current
#   roster season)
cli::cli_alert_info("JOB START")
pkgload::load_all()
print(sessionInfo())

seasons <- Sys.getenv("NFLVERSE_SEASONS", unset = "")
seasons <- if (nzchar(seasons)) {
  as.integer(strsplit(gsub("\\s", "", seasons), ",")[[1]])
} else {
  nflreadr::most_recent_season(roster = TRUE)
}
if (anyNA(seasons)) {
  cli::cli_abort("Invalid NFLVERSE_SEASONS: {.val {Sys.getenv('NFLVERSE_SEASONS')}}")
}

update_season <- function(season) {
  rosters <- build_rosters(season = season)

  if (nrow(rosters$weekly) == 0) {
    cli::cli_alert_danger("No weekly rosters to save")
  }

  if (nrow(rosters$weekly) > 0) {
    cli::cli_alert_info("Saving weekly rosters...")

    nflversedata::nflverse_save(
      data_frame = rosters$weekly,
      file_name = glue::glue("roster_weekly_{season}"),
      nflverse_type = "weekly roster data",
      release_tag = "weekly_rosters"
    )
    cli::cli_alert_success("Saved weekly rosters to nflverse-data@weekly_rosters")
  }

  if (nrow(rosters$season) == 0) {
    cli::cli_abort("No season rosters to save")
  }

  cli::cli_alert_info("Saving season rosters...")

  nflversedata::nflverse_save(
    data_frame = rosters$season,
    file_name = glue::glue("roster_{season}"),
    nflverse_type = "roster data",
    release_tag = "rosters"
  )

  cli::cli_alert_success("Saved season rosters to nflverse-data@rosters")
}

# A failed season doesn't stop the others, but fails the job at the end
failed <- integer()
for (season in seasons) {
  cli::cli_h1("Season {season}")
  ok <- tryCatch(
    {
      update_season(season)
      TRUE
    },
    error = function(e) {
      cli::cli_alert_danger("Season {season} failed: {conditionMessage(e)}")
      FALSE
    }
  )
  if (!ok) failed <- c(failed, season)
}

if (length(failed) > 0) {
  cli::cli_abort("Failed to update {cli::qty(length(failed))}season{?s} {failed}")
}
cli::cli_alert_success("JOB COMPLETE")
