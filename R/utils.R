#' Get ETA URL
#'
#' @param report_id Report ID (e.g. "eta539")
#' @return URL string
#' Get ETA URL
#'
#' @param report_id Report ID (e.g. "eta539")
#' @return URL string
get_eta_url <- function(report_id) {
    report_id <- tolower(report_id)

    # Try using the map if it exists
    map_path <- system.file("extdata", "report_map.csv", package = "ETAloadR")
    if (map_path == "") map_path <- "inst/extdata/report_map.csv"

    if (file.exists(map_path)) {
        report_map <- readr::read_csv(map_path, show_col_types = FALSE)
        match_idx <- which(tolower(report_map$report_type) == report_id)
        if (length(match_idx) > 0) {
            return(report_map$csv_url[match_idx[1]])
        }
    }

    # Fallback: Logic to map ID to filename
    # Default: ar + numeric part
    num <- gsub("[^0-9]", "", report_id)
    # Exceptions could be added here
    paste0("https://oui.doleta.gov/unemploy/csv/ar", num, ".csv")
}

#' View Dictionary
#'
#' @param report_id Optional. Filter by report type.
#' @export
view_dictionary <- function(report_filter = NULL) {
    dict_path <- system.file("extdata", "dictionary.csv", package = "ETAloadR")
    if (dict_path == "") dict_path <- "inst/extdata/dictionary.csv"

    d <- readr::read_csv(dict_path, show_col_types = FALSE)

    if (!is.null(report_filter)) {
        d <- dplyr::filter(d, report_type == tolower(report_filter))
    }
    return(d)
}
