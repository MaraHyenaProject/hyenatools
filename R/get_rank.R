#' Look up rank for hyenas on given dates
#'
#' Returns the rank of each hyena on the given date by looking up the
#' individual's entry in tblFemaleRanks for the corresponding year. If the
#' individual is not found in the ranks table and is 1.5 years old or younger
#' (based on birthdate in tblHyenas), the function returns its mother's rank
#' instead.
#'
#' @param ids One or more hyena ids.
#' @param dates One or more dates. If more than one date, length must match
#'   `ids`. If one date, it is recycled for each id.
#'
#' @return A data frame with columns `id`, `date`, `clan`, `rank`, `stan_rank`,
#'   and `used_mom_rank` (logical, TRUE when the mother's rank was used).
#'   Returns NA for rank columns when no rank can be determined.
#'
#' @examples
#' get_rank("bsh", "1999-01-01")
#' get_rank(c("bsh", "hg"), c("1999-01-01", "1999-06-15"))
#'
#' @export
get_rank <- function(ids, dates) {
  ##############################################################################
  ### Error checking ###
  if (!'hyenadata' %in% names(sessionInfo()$otherPkgs))
    warning('hyenadata package not loaded. This function may not work as expected.')

  if (!exists('tblFemaleRanks')) {
    data("tblFemaleRanks")
    warning('tblFemaleRanks not in environment. Loading tblFemaleRanks from hyenadata package')
  }

  if (!exists('tblHyenas')) {
    data("tblHyenas")
    warning('tblHyenas not in environment. Loading tblHyenas from hyenadata package')
  }

  if (any(is.na(ids)))
    warning('ids contains NAs')

  if (any(is.na(dates)))
    warning('dates contains NAs')

  ids <- tolower(as.character(ids))
  dates <- as.Date(dates)

  if (length(dates) == 1) {
    dates <- rep(dates, length(ids))
  }

  if (length(ids) != length(dates)) {
    stop('Length of ids and dates must match, or dates must be length 1.')
  }

  ##############################################################################
  ### Main logic ###

  df <- data.frame(
    id = ids,
    date = dates,
    year = as.numeric(format(dates, "%Y")),
    stringsAsFactors = FALSE
  )

  # Direct lookup in tblFemaleRanks
  result <- dplyr::left_join(
    df,
    tblFemaleRanks[, c("id", "year", "clan", "rank", "stan_rank")],
    by = c("id", "year")
  )
  result$used_mom_rank <- FALSE

  # For individuals missing from ranks table, check if they're <= 1.5 years old
  missing_rank <- is.na(result$rank)

  if (any(missing_rank)) {
    # Get mom and birthdate from tblHyenas
    hyena_info <- tblHyenas[match(result$id[missing_rank], tblHyenas$id),
                            c("id", "mom", "birthdate")]

    for (i in which(missing_rank)) {
      info_row <- match(result$id[i], hyena_info$id)
      if (is.na(info_row)) next

      mom_id <- hyena_info$mom[info_row]
      birthdate <- hyena_info$birthdate[info_row]

      if (is.na(mom_id) || is.na(birthdate)) next

      age_days <- as.numeric(difftime(result$date[i], birthdate, units = "days"))

      # 1.5 years = 547.5 days
      if (age_days < 0 || age_days > 547.5) next

      # Look up mother's rank for this year
      mom_rank <- tblFemaleRanks[tblFemaleRanks$id == mom_id &
                                   tblFemaleRanks$year == result$year[i], ]

      if (nrow(mom_rank) == 1) {
        result$clan[i] <- mom_rank$clan
        result$rank[i] <- mom_rank$rank
        result$stan_rank[i] <- mom_rank$stan_rank
        result$used_mom_rank[i] <- TRUE
      }
    }
  }

  # Warn about unresolved ranks
  still_missing <- is.na(result$rank)
  if (any(still_missing)) {
    missing_ids <- unique(result$id[still_missing])
    warning(paste(missing_ids, collapse = ', '),
            ' could not be assigned a rank. Returning NA.')
  }

  result[, c("id", "date", "clan", "rank", "stan_rank", "used_mom_rank")]
}
