# test_manual_dict.R
message("Testing with updated dictionary and logic...")
source("R/get_eta_report.R")
source("R/utils.R")

# 1. Test Dictionary
d <- view_dictionary("ar539")
print(head(d))
if (nrow(d) == 0) stop("Dictionary failed for ar539")

# 2. Test Fetching (with aliasing e.g. eta539)
tryCatch(
    {
        # Test valid input "ar539"
        msg <- "Testing 'ar539'..."
        message(msg)
        df1 <- get_eta_report("ar539")
        print(head(df1))

        # Test normalization "eta539" (function should convert to ar539 for lookup)
        msg <- "Testing 'eta539'..."
        message(msg)
        df2 <- get_eta_report("eta539")
        print(head(df2))

        if (ncol(df1) == ncol(df2)) message("Both inputs yield same structure.")
    },
    error = function(e) {
        message("Error: ", e$message)
    }
)
