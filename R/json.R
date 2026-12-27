#' Write a neoipcr object as plain JSON
#'
#' Writes plain, non-R-specific JSON suitable for consumers in other
#' languages (e.g. the NeoIPC.Reporting .NET service, JS tooling). Unlike
#' [jsonlite::serializeJSON()] — which wraps every value in an R type
#' descriptor and only round-trips through [jsonlite::unserializeJSON()] —
#' the output is a normal JSON document.
#'
#' The document does not hold everything that the R object does. A list becomes
#' an object, a tibble an array with one object per row, a factor its labels, a
#' date or a time an ISO 8601 string, and a vector of length 1 a single value.
#' Numbers keep at most 4 decimals, `NULL` and missing values become `null`,
#' and classes and other attributes are left out. neoipcr has no function that
#' turns the document back into its objects.
#'
#' This is a low-level serialiser: it removes nothing. Callers are
#' responsible for passing only data they intend to expose to the
#' consumer. For partner-facing reports, use the `include_*` options on
#' [dhis2_dataset_options()] at the import rather than relying on this
#' function to leave out sensitive columns. It does refuse a calculated dataset
#' in which a cell that the slot `withheld` names still holds a value (class
#' `neoipcr_withheld_value`).
#'
#' @param x The object to serialise.
#' @param file Output file path. If `NULL`, returns the JSON string.
#' @param pretty Whether to pretty-print the output.
#'
#' @return The JSON string. Returned invisibly when `file` is non-NULL.
#' @export
write_json <- function(x, file = NULL, pretty = FALSE) {
  # A calculated dataset must not serialize a value under a withheld
  # coordinate: the index says the report withholds the cell, and the file
  # would carry what the report hides. A benchmark is not re-checked here: a
  # lone benchmark no longer carries the datasets and column suffixes the
  # backstop needs, so `get_benchmark_data()` runs `.assert_benchmark_cells_blank`
  # over its joined tables as it builds — re-serializing one is safe unless it
  # was edited after that build.
  if (inherits(x, "neoipcr_rep_ds"))
    .assert_withheld_cells_blank(x)
  json <- jsonlite::toJSON(
    x,
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    Date = "ISO8601",
    POSIXt = "ISO8601",
    pretty = pretty
  )
  if (is.null(file)) {
    return(json)
  }
  output_dir <- dirname(file)
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  # A binary connection, because R translates LF to CRLF in text mode on Windows and
  # `writeLines(json, file)` would open the path as `file(file, "w")` — i.e. "wt". R's own
  # writeLines documentation says so: "the default separator is converted to the normal
  # separator for that platform (LF on Unix/Linux, CRLF on Windows). For more control, open a
  # binary connection and specify the precise value you want written to the file in sep."
  # `useBytes = TRUE` does not help — it governs re-encoding of marked strings, not newlines.
  # The output is consumed by other languages (the .NET service, JS tooling), so the bytes must
  # not depend on which platform serialised them. In binary mode `sep` is written literally,
  # which makes it the one thing deciding line endings; hence stating it explicitly.
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeLines(json, con, sep = "\n", useBytes = TRUE)
  invisible(json)
}
