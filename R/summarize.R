#' Summarise a data frame for use in AI prompts
#'
#' Produces a compact text summary of selected columns plus optional sample rows.
#'
#' @param df         Data frame.
#' @param cols       Character vector of column names to summarise.
#' @param sample_n   Integer. Number of sample rows to include. 0 = none.
#'
#' @return List with elements: summary (character), samples (character).
#' @export
summarize_for_ai <- function(df, cols, sample_n = 5L) {
  lines <- vapply(cols, function(col) {
    v <- df[[col]]
    if (is.numeric(v)) {
      sprintf("'%s' [Numeric]: range %s to %s | NAs: %d",
              col,
              round(min(v, na.rm = TRUE), 2),
              round(max(v, na.rm = TRUE), 2),
              sum(is.na(v)))
    } else if (inherits(v, c("Date", "POSIXt"))) {
      sprintf("'%s' [Date]: %s to %s",
              col, min(v, na.rm = TRUE), max(v, na.rm = TRUE))
    } else {
      top <- paste(
        head(names(sort(table(as.character(v)), decreasing = TRUE)), 6L),
        collapse = "; "
      )
      sprintf("'%s' [Text]: %d unique — top values: %s",
              col, length(unique(v[!is.na(v)])), top)
    }
  }, character(1L))

  sample_str <- ""
  if (sample_n > 0L && nrow(df) > 0L) {
    idx  <- if (nrow(df) > sample_n) sample(nrow(df), sample_n) else seq_len(nrow(df))
    samp <- df[idx, cols, drop = FALSE]
    sample_str <- paste(
      utils::capture.output(
        utils::write.table(samp, file = "", sep = " | ",
                           quote = FALSE, row.names = FALSE)
      ),
      collapse = "\n"
    )
  }

  list(summary = paste(lines, collapse = "\n"), samples = sample_str)
}
