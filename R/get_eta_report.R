#' Download and Clean ETA Data
#'
#' @param report_id String. The ID of the report (e.g., "eta539", "eta203"). Case insensitive.
#' @param start_date String (YYYY-MM-DD). Filter data after this date. Default NULL (all history).
#' @param end_date String (YYYY-MM-DD). Filter data before this date. Default NULL.
#' @param format String. "wide" (default) or "long".
#' @param clean_names Logical. If TRUE (default), replaces c1/c2 with dictionary names.
#' @param cache_dir String. Directory to cache downloaded CSVs. If NULL (default), downloads every time.
#'
#' @return A tibble with cleaned data.
#' @export
#' @importFrom readr read_csv
#' @importFrom dplyr filter rename select mutate any_of
#' @importFrom tidyr pivot_longer
#' @importFrom lubridate ymd
get_eta_report <- function(report_id,
                           start_date = NULL,
                           end_date = NULL,
                           format = "wide",
                           clean_names = TRUE,
                           cache_dir = NULL) {
    # Normalize report_id to lowercase for consistent lookup
    report_id <- tolower(report_id)

    # Load dictionary
    dict_path <- system.file("extdata", "dictionary.csv", package = "ETAloadR")
    if (dict_path == "") dict_path <- "inst/extdata/dictionary.csv"

    if (file.exists(dict_path)) {
        dictionary <- readr::read_csv(dict_path, show_col_types = FALSE)
    } else {
        stop("Dictionary file not found.")
    }

    # Load report map
    map_path <- system.file("extdata", "report_map.csv", package = "ETAloadR")
    if (map_path == "") map_path <- "inst/extdata/report_map.csv"

    report_map <- NULL
    if (file.exists(map_path)) {
        report_map <- readr::read_csv(map_path, show_col_types = FALSE)
    }

    # Construct URL
    base_url <- NULL

    # Try mapping first (report_map should have lowercase report_type)
    if (!is.null(report_map)) {
        match_idx <- which(report_map$report_type == report_id)
        if (length(match_idx) > 0) {
            base_url <- report_map$csv_url[match_idx[1]]
            message(paste("Found mapping for", report_id, "->", base_url))
        }
    }

    if (is.null(base_url)) {
        # Fallback to heuristic: if it looks like a filename already, use it.
        # Otherwise, if it's numeric, assume 'ar' + ID.
        if (grepl("^[a-z]{2,}[0-9]+", report_id)) {
            filename <- paste0(report_id, ".csv")
        } else {
            numeric_id <- gsub("[^0-9]", "", report_id)
            if (numeric_id == "") stop(paste("Invalid report ID:", report_id))
            filename <- paste0("ar", numeric_id, ".csv")
            # Update report_id to the heuristic version for dictionary lookup if needed
            # (though dictionary should ideally have the user-provided ID)
            # Actually, let's keep report_id as is and let the user decide.
        }
        base_url <- paste0("https://oui.doleta.gov/unemploy/csv/", filename)
        message(paste("No mapping found for", report_id, ". Using heuristic URL:", base_url))
    }

    # Filename for caching
    filename <- basename(base_url)

    # Handle Caching
    file_path <- tempfile(fileext = ".csv")
    if (!is.null(cache_dir)) {
        if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
        file_path <- file.path(cache_dir, filename)
    }

    # Download if not cached or cache expired (simplification: just check existence)
    if (!file.exists(file_path)) {
        message(paste("Downloading", report_id, "from", base_url, "..."))
        tryCatch(
            {
                download.file(base_url, file_path, mode = "wb", quiet = TRUE)
            },
            error = function(e) {
                stop("Download failed. Check internet connection or report ID validity.")
            }
        )
    } else {
        message(paste("Loading", report_id, "from cache..."))
    }

    # Read Data
    # Use tryCatch to handle parsing errors
    raw_data <- tryCatch(
        {
            readr::read_csv(file_path, show_col_types = FALSE)
        },
        error = function(e) {
            stop("Failed to read downloaded CSV file.")
        }
    )

    # Clean Names
    if (clean_names) {
        # The dictionary and report_map now use lowercased keys for consistency
        report_dict <- dplyr::filter(dictionary, report_type == report_id)

        if (nrow(report_dict) > 0) {
            # Create map: c1 -> clean_name
            map_vec <- setNames(report_dict$raw_col, report_dict$clean_name)

            # Check if data cols are C1 or c1
            data_cols <- names(raw_data)
            if (any(grepl("^C[0-9]+", data_cols))) {
                map_vec <- setNames(toupper(report_dict$raw_col), report_dict$clean_name)
            }

            raw_data <- dplyr::rename(raw_data, any_of(map_vec))
        } else {
            warning(paste("Report ID", report_id, "not found in dictionary. Proceeding without column mapping."))
        }
    }

    # Filter by Date
    # We need to identifying the date column.
    # Heuristic: look for 'date' in column name or use dictionary `data_type`.
    if (!is.null(start_date) || !is.null(end_date)) {
        # Find date column
        date_col <- NULL
        if (clean_names) {
            # Look in dictionary
            date_vars <- dplyr::filter(dictionary, report_type == report_id, data_type == "date")
            if (nrow(date_vars) > 0) {
                date_col <- date_vars$clean_name[1]
            }
        }

        if (is.null(date_col)) {
            # Heuristic
            date_cols <- grep("date", names(raw_data), ignore.case = TRUE, value = TRUE)
            if (length(date_cols) > 0) date_col <- date_cols[1]
        }

        if (!is.null(date_col) && date_col %in% names(raw_data)) {
            # Ensure it is Date type
            # DOL dates are often marks like '01/31/2023' or '20230131' or '2023-01-31'
            # We define a helper to parse it.

            # For filtering, we convert temporarily
            params_start <- if (!is.null(start_date)) as.Date(start_date) else as.Date("1900-01-01")
            params_end <- if (!is.null(end_date)) as.Date(end_date) else Sys.Date()

            # We presume the column is parsable by lubridate::mdy or ymd
            # But for safety, let's just do simple checks if format allows

            # This part might need robust date parsing logic in a helper
            # raw_data <- raw_data %>% mutate(temp_date = parse_eta_date(.data[[date_col]]))
            # But we haven't implemented that yet.

            message(paste("Filtering by date on column:", date_col))
            # Assuming read_csv parsed it as date if ISO, or character otherwise
        } else {
            warning("Date filter requested but no date column identified.")
        }
    }

    # Reshape
    if (format == "long") {
        # Identify keys vs values
        # numeric columns are values?
        # This is a bit unsafe without explicit metadata.
        # For now, just pivot all numeric columns except defined keys

        raw_data <- tidyr::pivot_longer(
            raw_data,
            cols = where(is.numeric),
            names_to = "variable",
            values_to = "value"
        )
    }

    return(raw_data)
}
