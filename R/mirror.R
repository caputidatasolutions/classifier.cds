#' Build a mirror ID map for a vector of values
#'
#' Creates an anonymous mapping from original values to IDs like MID_1, MID_2.
#' The AI sees only the MID_ codes; originals are restored after classification.
#'
#' @param vec Vector of values to anonymise.
#' @return Named character vector: names = original values, values = MID_xxx codes.
#' @export
#' @examples
#' map <- build_mirror_map(c("Alice", "Bob", "Alice", "Carol"))
#' # "Alice" -> "MID_1", "Bob" -> "MID_2", "Carol" -> "MID_3"
build_mirror_map <- function(vec) {
  vals <- unique(as.character(vec[!is.na(vec)]))
  ids  <- paste0("MID_", seq_along(vals))
  stats::setNames(ids, vals)
}

#' Apply a mirror map to a vector (original -> MID_xxx)
#'
#' @param vec Vector to transform.
#' @param map Named character vector from \code{build_mirror_map()}.
#' @return Character vector with original values replaced by MID codes.
#' @export
apply_mirror <- function(vec, map) {
  v <- as.character(vec)
  ifelse(v %in% names(map), map[v], v)
}

#' Reverse a mirror map (MID_xxx -> original)
#'
#' @param vec Vector of MID codes to restore.
#' @param map Named character vector from \code{build_mirror_map()}.
#' @return Character vector with MID codes replaced by original values.
#' @export
reverse_mirror <- function(vec, map) {
  rev_map <- stats::setNames(names(map), map)
  v <- as.character(vec)
  ifelse(v %in% names(rev_map), rev_map[v], v)
}

#' Verify that a mirror map was applied and reversed correctly
#'
#' Checks three things:
#' 1. No original values appear in the mirrored column (AI never saw real data)
#' 2. No MID_ codes remain in the restored column (all values were reversed)
#' 3. Original and restored columns are identical
#'
#' @param original_vec  The original column vector before mirroring.
#' @param mirrored_vec  The column after \code{apply_mirror()}.
#' @param restored_vec  The column after \code{reverse_mirror()}.
#' @param col_name      Column name used in messages (optional).
#'
#' @return A list with elements:
#'   \describe{
#'     \item{passed}{Logical. TRUE if all checks passed.}
#'     \item{originals_hidden}{Logical. No originals found in mirrored column.}
#'     \item{mids_cleared}{Logical. No MID_ codes found in restored column.}
#'     \item{roundtrip_match}{Logical. Restored matches original exactly.}
#'     \item{exposed_values}{Character vector of any originals found in mirrored (empty if clean).}
#'     \item{remaining_mids}{Character vector of any MID_ codes found in restored (empty if clean).}
#'     \item{mismatch_count}{Integer. Number of rows where restored != original.}
#'     \item{summary}{Human-readable summary string.}
#'   }
#' @export
#' @examples
#' original <- c("Alice", "Bob", "Carol", NA)
#' map      <- build_mirror_map(original)
#' mirrored <- apply_mirror(original, map)
#' restored <- reverse_mirror(mirrored, map)
#' verify_mirror(original, mirrored, restored, "name")
verify_mirror <- function(original_vec, mirrored_vec, restored_vec,
                           col_name = "column") {

  orig_chr     <- as.character(original_vec)
  mirror_chr   <- as.character(mirrored_vec)
  restored_chr <- as.character(restored_vec)

  orig_vals    <- unique(orig_chr[!is.na(original_vec)])

  # Check 1: no original values visible in mirrored column
  exposed      <- orig_vals[orig_vals %in% mirror_chr]
  originals_hidden <- length(exposed) == 0L

  # Check 2: no MID_ codes remain in restored column
  remaining_mids <- unique(restored_chr[grepl("^MID_", restored_chr)])
  mids_cleared   <- length(remaining_mids) == 0L

  # Check 3: roundtrip — restored matches original (ignoring NA)
  not_na       <- !is.na(original_vec)
  mismatches   <- sum(orig_chr[not_na] != restored_chr[not_na], na.rm = TRUE)
  roundtrip_ok <- mismatches == 0L

  passed <- originals_hidden && mids_cleared && roundtrip_ok

  summary_msg <- if (passed) {
    sprintf("'%s': Mirror verification PASSED. %d unique values anonymised and fully restored.",
            col_name, length(orig_vals))
  } else {
    parts <- c()
    if (!originals_hidden)
      parts <- c(parts, sprintf("%d original value(s) visible in mirrored output", length(exposed)))
    if (!mids_cleared)
      parts <- c(parts, sprintf("%d MID_ code(s) not restored", length(remaining_mids)))
    if (!roundtrip_ok)
      parts <- c(parts, sprintf("%d row(s) differ after roundtrip", mismatches))
    sprintf("'%s': Mirror verification FAILED — %s.", col_name, paste(parts, collapse = "; "))
  }

  list(
    passed           = passed,
    originals_hidden = originals_hidden,
    mids_cleared     = mids_cleared,
    roundtrip_match  = roundtrip_ok,
    exposed_values   = exposed,
    remaining_mids   = remaining_mids,
    mismatch_count   = mismatches,
    summary          = summary_msg
  )
}

#' Verify mirror maps for multiple columns at once
#'
#' @param original_df  Data frame with original values.
#' @param mirrored_df  Data frame after mirrors applied.
#' @param restored_df  Data frame after mirrors reversed.
#' @param mirror_cols  Character vector of column names that were mirrored.
#'
#' @return List of verification results, one per column, plus an overall "all_passed" element.
#' @export
verify_all_mirrors <- function(original_df, mirrored_df, restored_df, mirror_cols) {
  results <- lapply(mirror_cols, function(col) {
    verify_mirror(
      original_df[[col]],
      mirrored_df[[col]],
      restored_df[[col]],
      col_name = col
    )
  })
  names(results) <- mirror_cols
  results$all_passed <- all(vapply(results[mirror_cols], `[[`, logical(1L), "passed"))
  results
}
