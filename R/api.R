#' @keywords internal
`%||%` <- function(x, y) if (is.null(x)) y else x

#' Aggregate token usage across API calls
#'
#' @param current List with input_tokens and output_tokens (or NULL)
#' @param new     List with input_tokens and output_tokens (or NULL)
#' @return Combined usage list
#' @export
aggregate_usage <- function(current, new) {
  if (is.null(current)) return(new %||% list(input_tokens = 0L, output_tokens = 0L))
  if (is.null(new))     new <- list(input_tokens = 0L, output_tokens = 0L)
  list(
    input_tokens  = (current$input_tokens  %||% 0L) + (new$input_tokens  %||% 0L),
    output_tokens = (current$output_tokens %||% 0L) + (new$output_tokens %||% 0L)
  )
}

#' Format a token usage summary as a readable string
#'
#' @param usage List with input_tokens and output_tokens
#' @return Character string summary
#' @export
format_usage <- function(usage) {
  if (is.null(usage)) return("No usage recorded.")
  inp <- usage$input_tokens  %||% 0L
  out <- usage$output_tokens %||% 0L
  sprintf("Tokens used — Input: %s | Output: %s | Total: %s",
          formatC(inp, format = "d", big.mark = ","),
          formatC(out, format = "d", big.mark = ","),
          formatC(inp + out, format = "d", big.mark = ","))
}

#' Call the Claude API
#'
#' Sends a message to Claude and returns the response text and token usage.
#' Requires ANTHROPIC_API_KEY to be set in the environment.
#'
#' @param prompt       Character. The user message to send.
#' @param system_prompt Character or NULL. Optional system prompt.
#' @param model        Character. Claude model string. Default "claude-sonnet-4-5".
#' @param max_tokens   Integer. Maximum response tokens. Default 4096.
#' @param max_attempts Integer. Number of retry attempts. Default 3.
#'
#' @return List with elements: text (character), usage (list)
#' @export
call_claude <- function(prompt,
                        system_prompt = NULL,
                        model         = "claude-sonnet-4-5",
                        max_tokens    = 4096L,
                        max_attempts  = 3L) {

  api_key <- Sys.getenv("ANTHROPIC_API_KEY")
  if (nchar(api_key) == 0L)
    stop("ANTHROPIC_API_KEY is not set. Use Sys.setenv(ANTHROPIC_API_KEY = 'your-key').")

  body <- list(
    model      = model,
    max_tokens = max_tokens,
    messages   = list(list(role = "user", content = prompt))
  )
  if (!is.null(system_prompt)) body$system <- system_prompt

  response <- NULL
  for (attempt in seq_len(max_attempts)) {
    tryCatch({
      response <- httr::POST(
        url    = "https://api.anthropic.com/v1/messages",
        httr::add_headers(
          "x-api-key"         = api_key,
          "anthropic-version" = "2023-06-01",
          "content-type"      = "application/json"
        ),
        body   = jsonlite::toJSON(body, auto_unbox = TRUE),
        encode = "raw",
        httr::config(connecttimeout = 30L, timeout = 300L)
      )
    }, error = function(e) {
      message(sprintf("Claude API attempt %d failed: %s", attempt, e$message))
    })
    if (!is.null(response) && !httr::http_error(response)) break
    Sys.sleep(2 ^ attempt)
    response <- NULL
  }

  if (is.null(response) || httr::http_error(response)) {
    err <- if (is.null(response)) "Connection failed after retries."
           else httr::content(response, "text", encoding = "UTF-8")
    stop("Claude API error: ", err)
  }

  parsed <- jsonlite::fromJSON(
    httr::content(response, "text", encoding = "UTF-8"),
    simplifyDataFrame = FALSE
  )

  text  <- parsed$content[[1L]]$text
  usage <- list(
    input_tokens  = parsed$usage$input_tokens  %||% 0L,
    output_tokens = parsed$usage$output_tokens %||% 0L
  )
  list(text = text, usage = usage)
}

#' @keywords internal
clean_response_text <- function(x) {
  x <- trimws(x)
  x <- gsub("^```(?:json|csv)?\\s*\\n?", "", x, perl = TRUE)
  x <- gsub("\\n?```$", "", x)
  trimws(x)
}

#' @keywords internal
safe_json <- function(x) {
  tryCatch(
    jsonlite::fromJSON(x, simplifyDataFrame = FALSE),
    error = function(e) NULL
  )
}
