# nor_loc_hierarchy_from_to(from = 'county', to = 'municip')
nor_loc_hierarchy_from_to <- function(
  from,
  to,
  include_to_name = FALSE,
  border = csdata::config$border_nor
) {
  stopifnot(border == 2024)
  stopifnot(
    from %in%
      c(
        "wardoslo",
        "extrawardoslo",
        "wardbergen",
        "wardtrondheim",
        "wardstavanger",
        "missingwardoslo",
        "missingwardbergen",
        "missingwardtrondheim",
        "missingwardstavanger",
        "municip",
        "baregion",
        "county",
        "georegion",
        "mtregion",
        "notmainlandmunicip",
        "notmainlandcounty",
        "missingmunicip",
        "missingcounty"
      )
  )
  stopifnot(
    to %in%
      c(
        "wardoslo",
        "extrawardoslo",
        "wardbergen",
        "wardtrondheim",
        "wardstavanger",
        "missingwardoslo",
        "missingwardbergen",
        "missingwardtrondheim",
        "missingwardstavanger",
        "municip",
        "baregion",
        "county",
        "georegion",
        "mtregion",
        "notmainlandmunicip",
        "notmainlandcounty",
        "missingmunicip",
        "missingcounty"
      )
  )

  x <- get0("nor_locations_hierarchy_b2024", envir = asNamespace("csdata"))
  d <- copy(x)

  if (
    from %in%
      c(
        "wardoslo",
        "extrawardoslo",
        "wardbergen",
        "wardtrondheim",
        "wardstavanger"
      )
  ) {
    col_from <- "ward_code"
  } else if (
    from %in%
      c(
        "missingwardoslo",
        "missingwardbergen",
        "missingwardtrondheim",
        "missingwardstavanger"
      )
  ) {
    col_from <- "missingward_code"
  } else {
    col_from <- paste0(from, "_code")
  }

  if (
    to %in%
      c(
        "wardoslo",
        "extrawardoslo",
        "wardbergen",
        "wardtrondheim",
        "wardstavanger"
      )
  ) {
    col_to <- "ward_code"
    col_to_name <- "ward_name"
  } else if (
    to %in%
      c(
        "missingwardoslo",
        "missingwardbergen",
        "missingwardtrondheim",
        "missingwardstavanger"
      )
  ) {
    col_to <- "missingward_code"
    col_to_name <- "missingward_name"
  } else {
    col_to <- paste0(to, "_code")
    col_to_name <- paste0(to, "_name")
  }

  if (include_to_name) {
    d <- d[, c(col_from, col_to, col_to_name), with = FALSE]
  } else {
    d <- d[, c(col_from, col_to), with = FALSE]
  }
  d <- stats::na.omit(d)

  if (
    from %in%
      c(
        "wardoslo",
        "extrawardoslo",
        "wardbergen",
        "wardtrondheim",
        "wardstavanger",
        "missingwardoslo",
        "missingwardbergen",
        "missingwardtrondheim",
        "missingwardstavanger"
      )
  ) {
    d <- d[grep(paste0("^", from), get(col_from))]
    setnames(d, col_from, paste0(from, "_code"))
  }

  if (
    to %in%
      c(
        "wardoslo",
        "extrawardoslo",
        "wardbergen",
        "wardtrondheim",
        "wardstavanger",
        "missingwardoslo",
        "missingwardbergen",
        "missingwardtrondheim",
        "missingwardstavanger"
      )
  ) {
    d <- d[grep(paste0("^", to), get(col_to))]
    setnames(d, col_to, paste0(to, "_code"))
  }
  d <- unique(d)

  if (ncol(d) == 2) {
    setnames(d, c("from_code", "to_code"))
  } else {
    setnames(d, c("from_code", "to_code", "to_name"))
  }

  return(d)
}

#' Location hierarchies in Norway
#'
#' Returns a mapping between two geographic levels in Norway. Both `from` and
#' `to` accept character vectors. The function then returns every requested
#' combination, joined into a single data.table.
#'
#' A combination that the bundled hierarchy table cannot express returns a
#' zero-row data.table rather than an error. A `from` or `to` value of
#' `"baregion"` always does this, because the bundled table carries no
#' BA-region codes. Use [nor_locations_names()] to list the BA-regions
#' themselves.
#'
#' @param from Character vector. The source geographic granularity. One or more
#'   of: `"wardoslo"`, `"extrawardoslo"`, `"wardbergen"`, `"wardtrondheim"`,
#'   `"wardstavanger"`, `"missingwardoslo"`, `"missingwardbergen"`,
#'   `"missingwardtrondheim"`, `"missingwardstavanger"`, `"municip"`,
#'   `"baregion"`, `"county"`, `"georegion"`, `"mtregion"`,
#'   `"notmainlandmunicip"`, `"notmainlandcounty"`, `"missingmunicip"`,
#'   `"missingcounty"`.
#' @param to Character vector. The target geographic granularity. Same valid
#'   values as `from`.
#' @param include_to_name Logical. If `TRUE`, include the name of each `to`
#'   location as a third column `to_name`. Default `FALSE`.
#' @param border Integer. The geographic border year. Valid values: `2024`.
#'   Defaults to `csdata::config$border_nor`.
#' @returns A data.table with columns:
#'   \describe{
#'     \item{from_code}{Location code at the `from` granularity level.}
#'     \item{to_code}{Location code at the `to` granularity level.}
#'     \item{to_name}{Name of the `to` location (only present when
#'       `include_to_name = TRUE`).}
#'   }
#'   The table has no key set, and a combination the bundled hierarchy cannot
#'   express yields zero rows.
#' @seealso \code{vignette("csdata", package = "csdata")}, which calls
#'   \code{nor_locations_hierarchy_from_to()} on a worked example.
#'   \code{vignette("locations_norway", package = "csdata")} tabulates the
#'   `location_code` values returned by [nor_locations_names()], which are the
#'   values `from_code` and `to_code` are drawn from.
#' @examples
#' csdata::nor_locations_hierarchy_from_to(from = "wardoslo", to = "county")
#'
#' nrow(csdata::nor_locations_hierarchy_from_to(from = "municip", to = "county"))
#'
#' csdata::nor_locations_hierarchy_from_to(
#'   from = c("municip", "county"),
#'   to   = "georegion",
#'   include_to_name = TRUE
#' )[1:5]
#'
#' # baregion is accepted but the bundled hierarchy holds no BA-region codes
#' nrow(csdata::nor_locations_hierarchy_from_to(from = "municip", to = "baregion"))
#' @export
nor_locations_hierarchy_from_to <- function(
  from,
  to,
  include_to_name = FALSE,
  border = csdata::config$border_nor
) {
  plans <- expand.grid(
    from = from,
    to = to,
    stringsAsFactors = FALSE
  )
  retval <- vector("list", length = nrow(plans))
  for (i in seq_along(retval)) {
    retval[[i]] <- nor_loc_hierarchy_from_to(
      from = plans$from[i],
      to = plans$to[i],
      include_to_name,
      border
    )
  }
  retval <- unique(rbindlist(retval))
  return(retval)
}
