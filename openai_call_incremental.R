# API wrapper: structured JSON objects, clear failure reporting, no embedded credentials.
call_openai_json <- function(prompt_text, max_tokens = MAX_OUTPUT_TOKENS,
                             timeout_secs = API_TIMEOUT, retries = 2L) {
  key <- Sys.getenv("OPENAI_API_KEY", unset = "")
  if (!nzchar(key)) stop("Set OPENAI_API_KEY in ~/.Renviron before making API calls.")
  body <- list(
    model = MODEL, temperature = TEMPERATURE, max_tokens = max_tokens,
    response_format = list(type = "json_object"),
    messages = list(
      list(role = "system", content = "Return one valid JSON object only. Use the passage as the sole evidence. Never invent unsupported narrative elements."),
      list(role = "user", content = prompt_text)
    )
  )
  for (attempt in seq_len(retries + 1L)) {
    resp <- tryCatch(httr::POST(
      "https://api.openai.com/v1/chat/completions",
      httr::add_headers(Authorization = paste("Bearer", key),
                        `Content-Type` = "application/json"),
      body = jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"),
      httr::timeout(timeout_secs)
    ), error = function(e) { message("Connection error: ", conditionMessage(e)); NULL })
    if (!is.null(resp)) {
      code <- httr::status_code(resp)
      raw <- httr::content(resp, as = "text", encoding = "UTF-8")
      if (code >= 200 && code < 300) {
        envelope <- tryCatch(jsonlite::fromJSON(raw, simplifyVector = FALSE), error = function(e) NULL)
        if (!is.null(envelope$choices[[1]]$message$content)) {
          choice <- envelope$choices[[1]]
          if (!identical(choice$finish_reason, "length")) {
            answer <- tryCatch(jsonlite::fromJSON(choice$message$content,
                                                  simplifyVector = FALSE),
                               error = function(e) NULL)
            if (is.list(answer) && !is.null(names(answer))) return(list(ok = TRUE, data = answer, error = NA_character_))
          } else message("Response truncated (finish_reason=length). Increase MAX_OUTPUT_TOKENS.")
        }
        err <- "Response was not a complete JSON object"
      } else {
        err <- paste0("HTTP ", code, ": ", substr(raw, 1, 300))
      }
      message(err)
      if (code < 429 && code < 500) break
    } else err <- "Connection failed"
    if (attempt <= retries) Sys.sleep(min(2^attempt, 8))
  }
  list(ok = FALSE, data = NULL, error = err)
}
