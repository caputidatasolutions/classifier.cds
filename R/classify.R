#' Classify a single batch of rows
#'
#' @keywords internal
classify_batch <- function(batch_df, row_indices, cols, def_str, model) {
  batch_df$ROW_INDEX <- row_indices
  d_str <- paste(
    utils::capture.output(
      utils::write.table(
        batch_df[, c("ROW_INDEX", cols), drop = FALSE],
        row.names = FALSE, col.names = FALSE, quote = FALSE
      )
    ),
    collapse = "\n"
  )

  system_p <- paste(
    "You are a precise data classifier.",
    "Respond ONLY with raw CSV — no headers, no explanation, no markdown."
  )

  prompt <- sprintf(
    "Classification definitions:\n%s\n\nData rows (ROW_INDEX | columns):\n%s\n\n
For each row assign ONE numeric classification ID from the definitions above.
Use 99 if no category fits clearly.
Output ONLY raw CSV: ROW_INDEX,CLASSIFICATION_ID
No header row. No extra text. One row per input row.",
    def_str, d_str
  )

  res <- tryCatch(
    call_claude(prompt, system_p, model = model, max_tokens = 1024L),
    error = function(e) NULL
  )

  ids <- rep(99L, length(row_indices))

  if (!is.null(res) && !is.null(res$text)) {
    clean  <- clean_response_text(res$text)
    parsed <- tryCatch(
      utils::read.csv(text = clean, header = FALSE,
                      col.names = c("idx", "id"),
                      colClasses = "character",
                      stringsAsFactors = FALSE),
      error = function(e) NULL
    )
    if (!is.null(parsed) && nrow(parsed) > 0L) {
      parsed$idx <- suppressWarnings(as.integer(parsed$idx))
      parsed$id  <- suppressWarnings(as.integer(parsed$id))
      parsed     <- parsed[!is.na(parsed$idx) & !is.na(parsed$id), ]
      m          <- match(row_indices, parsed$idx)
      valid      <- !is.na(m)
      ids[valid] <- parsed$id[m[valid]]
    }
  }

  list(ids = ids, usage = if (is.null(res)) NULL else res$usage)
}

#' Classify a data frame using defined categories
#'
#' Sends data to Claude in batches and returns the original data frame with
#' classification columns appended.
#'
#' @param df          Data frame to classify. Should have mirror IDs applied
#'                    if using privacy masking.
#' @param original_df Data frame with original (un-mirrored) values. If NULL,
#'                    \code{df} is used for output.
#' @param cols        Character vector of column names to classify on.
#' @param definitions Data frame with columns: id, classification_name, definition.
#'                    Use output from \code{generate_definitions()} or
#'                    \code{parse_manual_definitions()}.
#' @param batch_size  Integer. Rows per API call. Default 40.
#' @param model       Character. Claude model. Default "claude-sonnet-4-5".
#' @param verbose     Logical. Print progress to console. Default TRUE.
#'
#' @return List with:
#'   \describe{
#'     \item{result}{Data frame: original_df with classification_name and definition appended.}
#'     \item{usage}{Cumulative token usage list.}
#'     \item{unclassified_n}{Number of rows assigned to Unclassified (id 99).}
#'     \item{summary}{Data frame of classification counts.}
#'   }
#' @export
classify_data <- function(df,
                           original_df = NULL,
                           cols,
                           definitions,
                           batch_size  = 40L,
                           model       = "claude-sonnet-4-5",
                           verbose     = TRUE) {

  if (is.null(original_df)) original_df <- df

  def_str   <- paste(
    sprintf("%d: %s — %s",
            definitions$id,
            definitions$classification_name,
            definitions$definition),
    collapse = "\n"
  )

  n         <- nrow(df)
  n_batches <- ceiling(n / batch_size)
  all_ids   <- integer(n)
  usage     <- NULL

  for (i in seq_len(n_batches)) {
    s <- (i - 1L) * batch_size + 1L
    e <- min(i * batch_size, n)
    if (verbose)
      message(sprintf("Batch %d / %d  (rows %d-%d)", i, n_batches, s, e))

    res        <- classify_batch(df[s:e, , drop = FALSE], s:e, cols, def_str, model)
    all_ids[s:e] <- res$ids
    usage      <- aggregate_usage(usage, res$usage)
  }

  result <- original_df
  result$classification_id <- all_ids
  result <- dplyr::left_join(result, definitions, by = c("classification_id" = "id"))
  result$classification_id <- NULL

  summ           <- as.data.frame(table(result$classification_name), stringsAsFactors = FALSE)
  names(summ)    <- c("classification_name", "n")
  summ           <- summ[order(-summ$n), ]
  unclassified_n <- sum(result$classification_name == "Unclassified", na.rm = TRUE)

  if (verbose) {
    message("\n", format_usage(usage))
    message(sprintf("Unclassified: %d / %d (%.1f%%)", unclassified_n, n, 100 * unclassified_n / n))
  }

  list(
    result         = result,
    usage          = usage,
    unclassified_n = unclassified_n,
    summary        = summ
  )
}
