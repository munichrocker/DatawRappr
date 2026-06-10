#' Lists all folders
#'
#' \lifecycle{maturing}
#' Returns all existing folders
#'
#' @param api_key Optional. A Datawrapper-API-key as character string. Defaults to "environment" - tries to automatically retrieve the key that's stored in the .Reviron-file by \code{\link{datawrapper_auth}}.
#'
#' @return A data.frame with columns: id, name, type, parentId, teamId, chartCount.
#' @author Benedict Witzenberger
#' @note This function builds a body for a API-call to the Datawrapper-API, and retrieves all folders a user or team have created.
#' @examples
#'
#' \dontrun{dw_list_folders()} # uses the preset key in the .Renviron-file
#'
#' \dontrun{response_list <- dw_list_folders()} # save the result to a variable
#'
#' @rdname dw_list_folders
#' @export
dw_list_folders <- function(api_key = "environment"){

  if (api_key == "environment") {
    api_key <- dw_get_api_key()
  }

  parsed <- dw_call_api("GET", "https://api.datawrapper.de/v3/folders", httr::add_headers(Authorization = paste("Bearer", api_key, sep = " ")),
                 encode = "json", .DATAWRAPPR_UA)

  folders <- parsed$list

  if (is.null(folders) || length(folders) == 0) {
    return(data.frame(id = character(), name = character(), type = character(),
                      parentId = character(), teamId = character(), chartCount = integer(),
                      stringsAsFactors = FALSE))
  }

  out <- do.call(rbind, lapply(folders, function(f) {
    df <- data.frame(
      id          = f$id %||% NA_character_,
      name        = f$name %||% NA_character_,
      type        = f$type %||% NA_character_,
      parentId    = f$parentId %||% NA_character_,
      teamId      = f$teamId %||% NA_character_,
      chartCount  = length(f$charts),
      stringsAsFactors = FALSE
    )

    # Add after data.frame() creation so the list stays one cell, not multiple columns.
    df$charts = list(f$charts)

    df
  }))

  return(out)

}

