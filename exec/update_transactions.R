# Build and release the transactions of a season (signings, trades, waivers,
# reserve list moves, terminations and others).
#
# Every run rebuilds whole seasons, so late corrections of the source arrive
# without merging old and new data.
#
# NFLVERSE_SEASONS: seasons to build, e.g. "2019,2023" (default: the current
#   roster season, in March also the new one)

first_season <- 1990L
release_tag <- "transactions"
release_repo <- "nflverse/nflverse-data"
# Failed downloads of nflreadr are errors instead of warnings and empty data
options(nflreadr.download_failure = "error")

current_season <- nflreadr::most_recent_season(roster = TRUE)
seasons <- Sys.getenv("NFLVERSE_SEASONS", unset = "")
seasons <- if (nzchar(seasons)) {
  suppressWarnings(as.integer(strsplit(gsub("\\s", "", seasons), ",")[[1]]))
} else if (format(Sys.Date(), "%m") == "03") {
  # The league year starts in the middle of March. Build the old and the new
  # season to get the last transactions of one and the first of the other.
  this_year <- as.integer(format(Sys.Date(), "%Y"))
  c(this_year - 1L, this_year)
} else {
  current_season
}
if (anyNA(seasons) || any(seasons < first_season)) {
  cli::cli_abort(
    "Invalid NFLVERSE_SEASONS: {.val {Sys.getenv('NFLVERSE_SEASONS')}}. \\
    Transactions start in {first_season}."
  )
}

# Stops here if the release doesn't exist
published_files <- system2(
  "gh",
  c(
    "release view",
    release_tag,
    "--repo",
    release_repo,
    "--json assets --jq '.assets[].name'"
  ),
  stdout = TRUE
)
if (!is.null(attr(published_files, "status"))) {
  cli::cli_abort("Can't list the files of release {.val {release_tag}}.")
}

update_season <- function(season) {
  transactions <- nflapi::nflapi_transactions(season)

  if (nrow(transactions) == 0) {
    if (season < current_season) {
      cli::cli_abort("Found no transactions. Won't upload.")
    }
    # The league year can start after March 15, when the load functions switch to
    # the new season. Upload a file without rows, so that they find one. The
    # comparison below keeps it from replacing published transactions.
    cli::cli_alert_info("Season {season} has no transactions yet")
  }

  # Older seasons lack many GSIS IDs. The players data can't fill them: it lacks
  # these players or has their ESB ID as gsis_id. esb_id is always there.
  cli::cli_alert_info(
    "{sum(is.na(transactions$gsis_id))} transaction{?s} without a gsis_id"
  )

  # Transactions are only added, apart from a few corrections
  file_name <- paste0("transactions_", season)
  if (paste0(file_name, ".rds") %in% published_files) {
    published <- nflreadr::rds_from_url(glue::glue(
      "https://github.com/{release_repo}/releases/download/",
      "{release_tag}/{file_name}.rds"
    ))
    if (nrow(transactions) < 0.9 * nrow(published)) {
      cli::cli_abort(
        "Found only {nrow(transactions)} transactions, but \\
        {nrow(published)} are published. Won't upload."
      )
    }
  }

  nflversedata::nflverse_save(
    data_frame = transactions,
    file_name = file_name,
    nflverse_type = "transactions",
    release_tag = release_tag,
    repo = release_repo
  )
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
  cli::cli_abort(
    "Failed to update {cli::qty(length(failed))}season{?s} {failed}"
  )
}
cli::cli_alert_success("JOB COMPLETE")
