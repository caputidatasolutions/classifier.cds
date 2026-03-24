#' Generate classification definitions using Claude
#'
#' Analyses the data and returns a data frame of classification categories
#' with names and definitions, ready to use with \code{classify_data()}.
#'
#' @param df         Data frame (should have mirror IDs applied if relevant).
#' @param cols       Character vector of column names to analyse.
#' @param min_cls    Integer. Minimum number of categories. Default 3.
#' @param max_cls    Integer. Maximum number of categories. Default 7.
#' @param context    Character. Brief description of the data and purpose.
#' @param guidance   Character. Additional strategy or variable definitions.
#' @param sample_n   Integer. Sample rows to send to Claude. Default 5.
#' @param model      Character. Claude model. Default "claude-sonnet-4-5".
#'
#' @return List with:
#'   \describe{
#'     \item{definitions}{Data frame with columns: id, classification_name, definition}
#'     \item{usage}{Token usage list}
#'     \item{raw_response}{Raw text from Claude}
#'   }
#' @export
generate_definitions <- function(df,
                                  cols,
                                  min_cls  = 3L,
                                  max_cls  = 7L,
                                  context  = "General classification",
                                  guidance = "",
                                  sample_n = 5L,
                                  model    = "claude-sonnet-4-5") {

  info     <- summarize_for_ai(df, cols, sample_n)
  guid_sec <- if (nzchar(trimws(guidance)))
    paste0("\n\nUSER GUIDANCE AND VARIABLE DEFINITIONS:\n", guidance, "\n")
  else ""

  system_p <- paste(
    "You are an expert data analyst. Generate clear, mutually exclusive",
    "classification categories based on the data provided.",
    "Always respond with valid JSON only — no markdown, no extra text."
  )

  prompt <- sprintf(
    "Context: %s%s\n\nColumn summaries:\n%s\n\nSample rows:\n%s\n\n
Create between %d and %d classification categories.
Return ONLY a JSON object with key \"definitions\" where each key is the
category name and each value is a concise definition (1-2 sentences).
Example: {\"definitions\":{\"Category A\":\"Description.\",\"Category B\":\"Description.\"}}",
    context, guid_sec, info$summary, info$samples, min_cls, max_cls
  )

  res    <- call_claude(prompt, system_p, model = model, max_tokens = 2048L)
  parsed <- safe_json(clean_response_text(res$text))

  defs_df <- NULL
  if (!is.null(parsed) && !is.null(parsed$definitions)) {
    nm      <- names(parsed$definitions)
    defs_df <- data.frame(
      id                  = seq_along(nm),
      classification_name = nm,
      definition          = unlist(parsed$definitions),
      stringsAsFactors    = FALSE
    )
    defs_df <- rbind(
      defs_df,
      data.frame(id = 99L, classification_name = "Unclassified",
                 definition = "No category matched.", stringsAsFactors = FALSE)
    )
  }

  list(definitions = defs_df, usage = res$usage, raw_response = res$text)
}

#' Parse manually entered definitions into a data frame
#'
#' Accepts a list of name/definition pairs and adds the standard Unclassified row.
#'
#' @param name_vec       Character vector of category names.
#' @param definition_vec Character vector of definitions (same length as name_vec).
#'
#' @return Data frame with columns: id, classification_name, definition.
#' @export
#' @examples
#' parse_manual_definitions(
#'   c("High Priority", "Low Priority"),
#'   c("Urgent items requiring immediate action.", "Items that can wait.")
#' )
parse_manual_definitions <- function(name_vec, definition_vec) {
  if (length(name_vec) != length(definition_vec))
    stop("name_vec and definition_vec must be the same length.")
  df <- data.frame(
    id                  = seq_along(name_vec),
    classification_name = as.character(name_vec),
    definition          = as.character(definition_vec),
    stringsAsFactors    = FALSE
  )
  if (!99L %in% df$id) {
    df <- rbind(df, data.frame(id = 99L, classification_name = "Unclassified",
                               definition = "Fallback — no match.", stringsAsFactors = FALSE))
  }
  df
}
