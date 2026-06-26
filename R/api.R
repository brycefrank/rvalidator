parameter_index <- function() {
  parameters <- c("wc", "snum", "rselected", "cselected", "pselected")

  tibble::tibble(
    parameter = parameters,
    endpoint = paste0("/fullreport/parameters/", parameters),
    description = c(
      "Evaluation group codes used to select inventories.",
      "Estimate attribute numbers and descriptions.",
      "Valid row grouping definitions for full reports.",
      "Valid column grouping definitions for full reports.",
      "Valid page grouping definitions for full reports."
    )
  )
}

request <- function(base_url, path) {
  httr2::request(base_url) |>
    httr2::req_url_path_append(path) |>
    httr2::req_user_agent("rvalidator/0.0.0.9000")
}

set_query <- function(req, query) {
  if (length(query) == 0L) {
    return(req)
  }

  do.call(httr2::req_url_query, c(list(req), query))
}

set_form <- function(req, body) {
  if (length(body) == 0L) {
    return(req)
  }

  do.call(httr2::req_body_form, c(list(req), body))
}

prepare_params <- function(params, output_format) {
  if (is.null(params) || !is.list(params)) {
    stop("`params` must be a named list.", call. = FALSE)
  }

  if (is.null(names(params)) || any(names(params) == "")) {
    stop("`params` must use non-empty names.", call. = FALSE)
  }

  params <- params[!vapply(params, is.null, logical(1))]

  if (is.null(params$outputFormat)) {
    params$outputFormat <- output_format
  }

  params
}

convert_data_frames <- function(x) {
  if (is.data.frame(x)) {
    return(tibble::as_tibble(x))
  }

  if (is.list(x)) {
    for (idx in seq_along(x)) {
      # Preserve NULL list entries so recursion does not shift later indices.
      x[idx] <- list(convert_data_frames(x[[idx]]))
    }
  }

  x
}

normalize_fullreport <- function(payload) {
  if (!is.list(payload)) {
    return(payload)
  }

  if (is.null(payload$estimates)) {
    payload$estimates <- tibble::tibble()
  }

  if (is.null(payload$totals)) {
    payload$totals <- tibble::tibble()
  }

  if (is.null(payload$subtotals) || !is.list(payload$subtotals)) {
    payload$subtotals <- list()
  }

  if (length(payload$subtotals) > 0L) {
    for (idx in seq_along(payload$subtotals)) {
      if (is.null(payload$subtotals[[idx]])) {
        payload$subtotals[idx] <- list(tibble::tibble())
      }
    }
  }

  if (is.null(payload$metadata) || !is.list(payload$metadata)) {
    payload$metadata <- list()
  }

  if (is.null(payload$metadata$warnings)) {
    payload$metadata$warnings <- list()
  }

  payload
}

parse_fullreport <- function(text) {
  payload <- jsonlite::fromJSON(text, simplifyDataFrame = TRUE)
  payload <- convert_data_frames(payload)
  normalize_fullreport(payload)
}

clean_cell_text <- function(nodes) {
  vapply(
    nodes,
    function(node) {
      text <- xml2::xml_text(node, trim = TRUE)
      gsub("[[:space:]]+", " ", text)
    },
    character(1)
  )
}

parse_parameter_table <- function(text) {
  document <- xml2::read_html(text)
  table <- xml2::xml_find_first(document, ".//table")

  if (inherits(table, "xml_missing")) {
    stop("No parameter table found in the response.", call. = FALSE)
  }

  rows <- xml2::xml_find_all(table, ".//tr")
  header <- clean_cell_text(xml2::xml_find_all(rows[[1]], ".//th|.//td"))

  values <- list()

  if (length(rows) > 1L) {
    values <- lapply(rows[-1], function(row) {
      cells <- clean_cell_text(xml2::xml_find_all(row, "./th|./td"))

      if (length(cells) == 0L) {
        return(NULL)
      }

      length(cells) <- length(header)
      cells
    })

    values <- Filter(Negate(is.null), values)
  }

  if (length(values) == 0L) {
    body <- xml2::xml_find_first(table, "./tbody")

    if (!inherits(body, "xml_missing")) {
      cells <- clean_cell_text(xml2::xml_find_all(body, "./th|./td"))

      if (length(cells) > 0L) {
        row_count <- length(cells) %/% length(header)

        if (row_count == 0L) {
          stop("Parameter table body did not contain complete rows.", call. = FALSE)
        }

        cells <- cells[seq_len(row_count * length(header))]
        values <- split(cells, ceiling(seq_along(cells) / length(header)))
      }
    }
  }

  if (length(values) == 0L) {
    empty <- stats::setNames(rep_len(list(character()), length(header)), header)
    return(tibble::as_tibble(empty))
  }

  out <- as.data.frame(do.call(rbind, values), stringsAsFactors = FALSE)
  names(out) <- header
  tibble::as_tibble(out)
}

#' Return the base FIADB API URL
#'
#' @return A length-1 character string.
#' @export
base_url <- function() {
  "https://apps.fs.usda.gov/fiadb-api"
}

#' Build a GET URL for the FIADB fullreport endpoint
#'
#' @param params Named list of FIADB `/fullreport` parameters.
#' @param output_format Response format to use when `params$outputFormat` is not
#'   provided.
#' @param base_url Base FIADB API URL.
#'
#' @return A length-1 character string containing the request URL.
#' @export
fullreport_url <- function(params,
                           output_format = "NJSON",
                           base_url = NULL) {
  if (is.null(base_url)) {
    base_url <- get("base_url", mode = "function")()
  }

  params <- prepare_params(params, output_format = output_format)
  req <- request(base_url, "fullreport")
  req <- set_query(req, params)
  req$url
}

#' Request a FIADB full report
#'
#' @param params Named list of FIADB `/fullreport` parameters.
#' @param method HTTP method to use.
#' @param output_format Response format to use when `params$outputFormat` is not
#'   provided.
#' @param base_url Base FIADB API URL.
#'
#' @return For JSON formats, a parsed list with data frames converted to
#'   tibbles. For non-JSON formats, the raw response body as a string.
#' @export
fullreport <- function(params,
                       method = c("GET", "POST"),
                       output_format = "NJSON",
                       base_url = NULL) {
  if (is.null(base_url)) {
    base_url <- get("base_url", mode = "function")()
  }

  method <- match.arg(method)
  params <- prepare_params(params, output_format = output_format)

  req <- request(base_url, "fullreport")
  req <- switch(
    method,
    GET = set_query(req, params),
    POST = set_form(req, params)
  )

  response <- httr2::req_perform(req)
  body <- httr2::resp_body_string(response)
  format <- toupper(as.character(params$outputFormat[[1]]))

  if (grepl("JSON$", format)) {
    return(parse_fullreport(body))
  }

  body
}

#' List documented fullreport parameter names
#'
#' @return A character vector of documented `/fullreport/parameters/*`
#'   names.
#' @export
parameter_names <- function() {
  parameter_index()$parameter
}

#' Fetch a FIADB parameter dictionary table
#'
#' @param parameter A documented FIADB `/fullreport/parameters/*` name such as
#'   `"snum"` or `"wc"`. If `NULL`, returns the built-in index of documented
#'   parameter dictionaries.
#' @param base_url Base FIADB API URL.
#'
#' @return A tibble parsed from the FIADB parameter dictionary HTML table, or
#'   the built-in parameter index when `parameter` is `NULL`.
#' @export
parameters <- function(parameter = NULL,
                       base_url = NULL) {
  if (is.null(base_url)) {
    base_url <- get("base_url", mode = "function")()
  }

  if (is.null(parameter)) {
    return(parameter_index())
  }

  if (!is.character(parameter) || length(parameter) != 1L || is.na(parameter) || !nzchar(parameter)) {
    stop("`parameter` must be a length-1 character string.", call. = FALSE)
  }

  req <- request(base_url, c("fullreport", "parameters", parameter))
  response <- httr2::req_perform(req)
  parse_parameter_table(httr2::resp_body_string(response))
}
