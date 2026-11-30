#' Attempt to match supplied column names to the standard names in the app
#' 
#' Scans the list of column names in the supplied data frame. If any of those
#' names contains the an exact match for the standard name `std_name` it returns
#' that name as the selected item for the select input.
#' 
#' @param std_name String. The standard name to match against.
#' @param user_cols List. The list of column names in the data supplied.
#' 
#' @return String or NA

match_variables <- function(std_name, user_cols) {
  
  norm_cols <- tolower(gsub("[^[:alnum:]]", "", user_cols))
  pattern   <- paste0("[a-z]*(", std_name, ")[a-z]*")
  score     <- sapply(norm_cols, function(u) { grep(pattern, u) })
  match     <- which.max(score)
  
  if (length(match) != 0) user_cols[match] else NA_character_

}

# ---------------------------------------------------------------------------- #
# ENCODING FIX ----
# ---------------------------------------------------------------------------- #
# Added to fix a freeze on the "Specify incidence variables" page.
#
# THE PROBLEM: Excel's plain "CSV (Comma delimited)" option saves files in
# Windows-1252 encoding, not UTF-8. Characters such as curly apostrophes
# (Hodgkin's), en dashes and accented letters (e.g. e with a grave accent) are
# stored as single bytes that are NOT valid UTF-8. R reads them as-is, and when
# the app builds the dropdown lists it sends invalid text to the browser, which
# stops the page from updating (and nothing prints in the R console).
#
# THE FIX: Right after a file is read, convert any invalid text to UTF-8.
# Text that is already valid UTF-8 (including plain ASCII) is left untouched.
# ---------------------------------------------------------------------------- #

#' Convert invalid UTF-8 text from Windows-1252 to UTF-8
#'
#' Only strings that are not valid UTF-8 are converted, so clean text is never
#' altered. Windows-1252 (not Latin-1) is used because the two differ for
#' characters like curly quotes and dashes, which are common in cancer names.
#' Bytes that Windows-1252 leaves undefined become "?" instead of NA.
#'
#' @param x Character vector.
#' @return Character vector, valid UTF-8.
#' @noRd
iconv_if_bad <- function(x) {
  bad <- !is.na(x) & !validUTF8(x)                     # which strings are broken?
  x[bad] <- iconv(x[bad], from = "CP1252", to = "UTF-8", sub = "?")
  x
}

#' Apply the encoding fix to a whole uploaded dataset
#'
#' Cleans the column names and every text column. Numbers, dates and other
#' column types are left alone. Called once, right after each file is read.
#'
#' @param df A data frame, data.table or tibble from the file reader.
#' @return A plain data frame with valid UTF-8 column names and text.
#' @noRd
fix_encoding <- function(df) {
  df <- as.data.frame(df)             # plain data frame: avoids data.table
  # changing the original by reference
  names(df) <- iconv_if_bad(names(df))                 # column names
  for (nm in names(df)) {                              # text columns only
    if (is.character(df[[nm]])) df[[nm]] <- iconv_if_bad(df[[nm]])
  }
  df
}
