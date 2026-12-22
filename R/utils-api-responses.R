#' Process OSF API responses
#'
#' Convert HttpResponse objects to R lists.
#'
#' JSON objects returned by succesful requests are converted to lists and
#' undergo some additional processing. Currently this only includes converting
#' embedded dates to POSIXct objects.
#'
#' When a request fails the OSF API will return a JSON object with a key
#' \code{errors} containing error messages and additional information about the
#' failure. These are also converted to lists and returned without erroring so
#' that the parent functions can determine how to proceed.
#'
#' @param res HTTP response from the OSF or Waterbutler API
#'
#' @return list
#'
#' @noRd
#' @importFrom jsonlite fromJSON
process_response <- function(res) {
  stopifnot(class(res)[1] == "HttpResponse")

  if (res$status_code > 500) {
    body <- res$parse("UTF-8")
    if (res$status_code == 503L) {
      maintenance_mode <- tryCatch(
        jsonlite::parse_json(body)[["meta"]][["maintenance_mode"]],
        error = function(e) NULL
      )
      if (isTRUE(maintenance_mode)) {
        abort(paste(
          "The OSF API is in maintenance mode (HTTP 503).",
          "Check https://status.cos.io for updates and try again later."
        ))
      }
    }
    abort(paste0(
      "Encountered an unexpected error with the OSF API\n",
      "Please report this at https://github.com/ropensci/osfr/issues\n",
      "* Status code: ", res$status_code, "\n",
      "* Request: ", res$request$url$url, "\n",
      "* Resonse: \n", body
    ))
  }

  out <- jsonlite::fromJSON(res$parse("UTF-8"), simplifyVector = FALSE)
  domain <- crul::url_parse(res$url)$domain

  if (grepl("files", domain)) {
    out <- .process_wb_response(out)
  } else {
    out <- .process_osf_response(out)
  }

  if (!is.null(out$errors)) out$status_code <- res$status_code
  out
}

.process_osf_response <- function(x) {
  if (is.null(x$errors)) {
    # process dates in successful responses
    x["data"] <- purrr::modify_depth(
      x["data"],
      .f = parse_datetime_attrs,
      .depth = ifelse(is_entity_collection(x), 2, 1)
    )
  }

  x
}

.process_wb_response <- function(x) {

  # Waterbutler errors contain a `message` key. Older versions also included a
  # `code` key with the HTTP status code, but current versions omit it.
  if (!is.null(x$code) || !is.null(x$message)) {
    # reformat waterbutler's error response to be consistent with OSF's
    x <- list(
      errors = list(list(detail = x$message))
    )
  } else {
    # waterbutler returns modified and modified_utc, to be consistent with osf
    # responses we store the `modified_utc` value in the `modified`
    x$data$attributes$modified <- parse_datetime(x$data$attributes$modified_utc)
    x$data$attributes$modified_utc <- NULL
  }
  x
}

#' Stop and report API errors
#' @param x list returned by \code{process_response()}
#' @noRd
raise_error <- function(x) {
  if (is.null(x$errors)) return(invisible())

  detail <- x$errors[[1]]$detail
  code <- x$status_code

  if (code %in% c(401L, 403L)) {
    auth_hint <- paste0(
      "Authentication failed (HTTP ", code, ").",
      if (!is.null(detail) && nzchar(detail)) paste0("\n\n", detail, "."),
      "\n\nTroubleshooting steps:",
      "\n- Verify your PAT is correct with Sys.getenv(\"OSF_PAT\")",
      "\n- Generate a new token at https://osf.io/settings/tokens/",
      "\n- Re-authenticate with osf_auth()",
      "\n- Ensure your token has the required scopes for this operation\n\n"
    )
    stop(auth_hint, call. = FALSE)
  }

  http_error(code, detail)
}

# Convert datetime attributes to POSIXct objects
# param x an OSF response list that contains an attributes element
parse_datetime_attrs <- function(x) {
  stopifnot(is.list(x))
  stopifnot("attributes" %in% names(x))

  dt_keys <- intersect(
    c("date_registered", "date_created", "date_modified", "modified_utc"),
    names(x$attributes)
  )

  dt_vals <- lapply(x$attributes[dt_keys], parse_datetime)

  x$attributes <- modifyList(x$attributes, dt_vals)
  return(x)
}

# Some OSF responses contain empty date fields e.g., creating new folders
# this wrapper around as.POSIXct will pass through NULLs instead of erroring
#
# Staring with API v2.2 all date fields are standardized to UTC
parse_datetime <- function(x) {
  if (is.null(x)) return(x)
  as.POSIXct(x, format = "%Y-%m-%dT%X", tz = "UTC")
}

# https://developer.osf.io/#tag/Entities-and-Entity-Collections
is_entity_collection <- function(x) is.null(names(x$data))
