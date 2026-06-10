#' Lists all charts
#'
#' Returns all created Datawrapper charts by the current user.
#'
#' @param api_key Required. A Datawrapper-API-key as character string. Defaults to "environment" - tries to automatically retrieve the key that's stored in the .Reviron-file by \code{\link{datawrapper_auth}}.
#' @param userId Optional. A numeric. Only return charts created by a certain user id.
#' @param published Optional. A string. Use true or false (lowercase) to use this filter.
#' @param search Optional. A string. Use this filter to search for a certain character string.
#' @param order Optional. A string. DESC by default, might be changed to "ASC".
#' @param orderBy Optional. A string. Is set to "createdAt" by default. Might be changed to: "id", "email", "name".
#' @param limit Optional. A numeric. Defaults to 100. Number of charts to be retrieved per page.
#' @param fetch_all Optional. Logical, defaults to FALSE. If TRUE, automatically paginates to retrieve all charts beyond the limit.
#'
#' @return A data.frame of all created charts. Not including all metadata, which can be retrievd for a single chart using \code{\link{dw_retrieve_chart_metadata}}.
#' \item{total}{Total number of created charts.}
#' @author Benedict Witzenberger, Bob Rudis
#' @examples
#'
#' \dontrun{dw_list_charts("aBcDE")} # uses the preset key in the .Renviron-file
#'
#' \dontrun{response_list <- dw_list_charts()} # save list of charts into variable
#'
#' \dontrun{response_list <- dw_list_charts(fetch_all = TRUE)} # retrieve all charts with pagination
#'
#' @rdname dw_list_charts
#' @export
dw_list_charts <- function(api_key = "environment", userId = NULL, published = NULL, search = NULL, order = "DESC", orderBy = "createdAt", limit = NULL, fetch_all = FALSE) {

  if (api_key == "environment") {
    api_key <- dw_get_api_key()
  }

  charts_query <- list(order = order, orderBy = orderBy)

  if (!is.null(userId)) {charts_query <- c(charts_query, list(userId = userId))}
  if (!is.null(published)) {charts_query <- c(charts_query, list(published = published))}
  if (!is.null(search)) {charts_query <- c(charts_query, list(search = search))}
  if (!is.null(limit)) {charts_query <- c(charts_query, list(limit = limit))}

  page_limit <- if (!is.null(limit)) limit else 100L
  charts_query[["limit"]] <- page_limit

  parsed <- dw_call_api("GET", "https://api.datawrapper.de/v3/charts",
                 httr::add_headers(Authorization = paste("Bearer", api_key, sep = " ")),
                 query = charts_query, encode = "json", .DATAWRAPPR_UA)

  all_charts <- parsed$list

  if (isTRUE(fetch_all)) {
    total <- parsed$total
    offset <- page_limit
    while (!is.null(total) && offset < total) {
      page_query <- c(charts_query, list(offset = offset))
      parsed <- dw_call_api("GET", "https://api.datawrapper.de/v3/charts",
                     httr::add_headers(Authorization = paste("Bearer", api_key, sep = " ")),
                     query = page_query, encode = "json", .DATAWRAPPR_UA)
      all_charts <- c(all_charts, parsed$list)
      offset <- offset + page_limit
    }
  }

  out <- do.call(rbind, lapply(all_charts, function(x) as.data.frame(x, stringsAsFactors = FALSE)))

  return(out)

}
