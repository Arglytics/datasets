# Run from this folder: setwd("/path/to/npf_incremental_v2")
source("config_incremental.R")
source("openai_call_incremental.R")
source("Prompt_builder_incremental_revised.R")

required <- c("httr", "jsonlite", "readr", "dplyr")
missing_pkgs <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs)) stop("Install R packages: ", paste(missing_pkgs, collapse = ", "))
if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR, recursive = TRUE)

load_development_docs <- function() {
  if (!file.exists(NEWS_CSV)) stop("News CSV not found: ", NEWS_CSV)
  if (!file.exists(CONGRESS_CSV)) stop("Congress CSV not found: ", CONGRESS_CSV)
  news <- readr::read_csv(NEWS_CSV, col_types = readr::cols(.default = "c"), show_col_types = FALSE)
  congress <- readr::read_csv(CONGRESS_CSV, col_types = readr::cols(.default = "c"), show_col_types = FALSE)
  if (!all(c("GOID", "Text") %in% names(news))) stop("Expected news columns GOID and Text; found: ", paste(names(news), collapse = ", "))
  if (!all(c("document_id", "extracted_text") %in% names(congress))) stop("Expected Congress columns document_id and extracted_text; found: ", paste(names(congress), collapse = ", "))
  n <- data.frame(doc_id = as.character(news$GOID), paragraph_text = news$Text,
                  source = "News", stringsAsFactors = FALSE)
  c <- data.frame(doc_id = as.character(congress$document_id),
                  paragraph_text = congress$extracted_text,
                  source = "Congress", stringsAsFactors = FALSE)
  n <- n[n$doc_id %in% NEWS_IDS, , drop = FALSE]
  c <- c[c$doc_id %in% CONGRESS_IDS, , drop = FALSE]
  if (nrow(n) != 5L || nrow(c) != 5L || anyDuplicated(n$doc_id) || anyDuplicated(c$doc_id)) {
    stop("Expected 5 UNIQUE news IDs and 5 UNIQUE Congressional IDs. Found ", nrow(n), " and ", nrow(c), ". Check input IDs and duplicates.")
  }
  docs <- rbind(n[match(NEWS_IDS, n$doc_id), , drop = FALSE],
                c[match(CONGRESS_IDS, c$doc_id), , drop = FALSE])
  if (anyNA(docs$paragraph_text) || any(!nzchar(trimws(docs$paragraph_text)))) stop("Missing/empty document texts.")
  docs
}

value_as_text <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NA_character_)
  if (is.list(x)) return(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null")))
  if (length(x) != 1L || is.na(x)) return(NA_character_)
  as.character(x)
}

normalize_result <- function(raw) {
  if (is.null(raw)) return(NULL)
  fields <- c("event", "event_description", "setting", "characters", "plot", "moral")
  normalized <- setNames(vector("list", length(fields)), fields)
  for (key in fields) normalized[key] <- list(raw[[key]])
  if (is.null(normalized$characters) || !is.list(normalized$characters)) normalized$characters <- list()
  normalized
}

role_names <- function(chars, wanted) {
  if (!is.list(chars) || !length(chars)) return(NA_character_)
  actors <- vapply(chars, function(ch) {
    if (!is.list(ch) || is.null(ch$role) || is.null(ch$actor)) return(NA_character_)
    if (!identical(tolower(trimws(as.character(ch$role))), tolower(wanted))) return(NA_character_)
    as.character(ch$actor)[1]
  }, character(1))
  actors <- actors[!is.na(actors) & nzchar(actors)]
  if (length(actors)) paste(unique(actors), collapse = "; ") else NA_character_
}

make_row <- function(doc, stage, answer, status, error = NA_character_) {
  chars <- if (is.null(answer)) list() else answer$characters
  data.frame(
    doc_id = doc$doc_id, source = doc$source, stage = stage,
    status = status, error = error, model = MODEL,
    event = if (is.null(answer)) NA_character_ else value_as_text(answer$event),
    event_description = if (is.null(answer)) NA_character_ else value_as_text(answer$event_description),
    setting = if (is.null(answer)) NA_character_ else value_as_text(answer$setting),
    hero = role_names(chars, "Hero"), villain = role_names(chars, "Villain"),
    victim = role_names(chars, "Victim"),
    characters_json = as.character(jsonlite::toJSON(chars, auto_unbox = TRUE, null = "null")),
    plot = if (is.null(answer)) NA_character_ else value_as_text(answer$plot),
    moral = if (is.null(answer)) NA_character_ else value_as_text(answer$moral),
    stringsAsFactors = FALSE
  )
}

run_stage_call <- function(doc, stage, prompt, output_file, prompt_log) {
  prompt_log[[length(prompt_log) + 1L]] <- data.frame(doc_id = doc$doc_id,
    stage = stage, prompt = prompt, stringsAsFactors = FALSE)
  if (DRY_RUN) return(list(answer = NULL, status = "DRY_RUN", error = NA_character_, log = prompt_log))
  reply <- call_openai_json(prompt)
  if (!isTRUE(reply$ok)) return(list(answer = NULL, status = "FAILED", error = reply$error, log = prompt_log))
  answer <- normalize_result(reply$data)
  jsonlite::write_json(answer, output_file, auto_unbox = TRUE, pretty = TRUE, null = "null")
  Sys.sleep(PAUSE_SECONDS)
  list(answer = answer, status = "OK", error = NA_character_, log = prompt_log)
}

run_experiment <- function() {
  docs <- load_development_docs()
  message("Loaded ", nrow(docs), " development documents (5 news, 5 Congress).")
  readr::write_csv(docs[, c("doc_id", "source")], file.path(OUTPUT_DIR, "development_doc_ids.csv"))
  if (DRY_RUN) message("DRY_RUN is TRUE: build prompts without sending API calls.")
  if (!DRY_RUN && !nzchar(Sys.getenv("OPENAI_API_KEY"))) stop("OPENAI_API_KEY missing from environment")
  all_rows <- list(); prompt_log <- list(); counter <- 0L
  raw_dir <- file.path(OUTPUT_DIR, "raw_json")
  if (!dir.exists(raw_dir)) dir.create(raw_dir)
  for (i in seq_len(nrow(docs))) {
    doc <- docs[i, , drop = FALSE]
    paragraph <- doc$paragraph_text[[1]]
    message("Document ", i, "/", nrow(docs), ": ", doc$doc_id)
    answers <- list()
    for (stage in c("P0", "P1", "P2")) {
      prompt <- build_joint_prompt(paragraph, stage)
      result <- run_stage_call(doc, stage, prompt,
        file.path(raw_dir, paste0(sprintf("%02d", i), "_", stage, ".json")), prompt_log)
      prompt_log <- result$log
      answers[[stage]] <- result$answer
      counter <- counter + 1L
      all_rows[[counter]] <- make_row(doc, stage, result$answer, result$status, result$error)
    }
    # P3: first call identifies the event, second call extracts event-anchored NPF.
    event_prompt <- build_event_identification_prompt(paragraph)
    identified <- run_stage_call(doc, "P3_event_step", event_prompt,
      file.path(raw_dir, paste0(sprintf("%02d", i), "_P3_event_step.json")), prompt_log)
    prompt_log <- identified$log
    if (!is.null(identified$answer)) {
      event <- identified$answer$event
      description <- identified$answer$event_description
      if (!is.null(event) && !is.null(description) &&
          is.character(event) && is.character(description) &&
          length(event) == 1 && length(description) == 1 &&
          !is.na(event) && !is.na(description) && nzchar(event)) {
        p3_prompt <- build_event_anchored_prompt(paragraph, event, description)
        p3 <- run_stage_call(doc, "P3", p3_prompt,
          file.path(raw_dir, paste0(sprintf("%02d", i), "_P3.json")), prompt_log)
        prompt_log <- p3$log
      } else p3 <- list(answer = NULL, status = "NO_EVENT", error = "Event identification returned null/incomplete event", log = prompt_log)
    } else p3 <- list(answer = NULL,
      status = if (DRY_RUN) "DRY_RUN" else "FAILED_UPSTREAM",
      error = "Event step unavailable", log = prompt_log)
    counter <- counter + 1L
    all_rows[[counter]] <- make_row(doc, "P3", p3$answer, p3$status, p3$error)
    # P4 verifies precisely the P3 draft, so P3->P4 differences isolate verification.
    if (!is.null(p3$answer)) {
      p4 <- run_stage_call(doc, "P4", build_verification_prompt(paragraph, p3$answer, "whole"),
        file.path(raw_dir, paste0(sprintf("%02d", i), "_P4.json")), prompt_log)
      prompt_log <- p4$log
    } else p4 <- list(answer = NULL, status = if (DRY_RUN) "DRY_RUN" else "FAILED_UPSTREAM",
                    error = "P3 unavailable", log = prompt_log)
    counter <- counter + 1L
    all_rows[[counter]] <- make_row(doc, "P4", p4$answer, p4$status, p4$error)
    if (RUN_MORAL_COMPARISON) {
      if (!is.null(p3$answer)) {
        alt <- run_stage_call(doc, "P4_moral_diagnostic",
          build_verification_prompt(paragraph, p3$answer, "moral"),
          file.path(raw_dir, paste0(sprintf("%02d", i), "_P4_moral_diagnostic.json")), prompt_log)
        prompt_log <- alt$log
      } else alt <- list(answer = NULL, status = if (DRY_RUN) "DRY_RUN" else "FAILED_UPSTREAM",
                       error = "P3 unavailable", log = prompt_log)
      counter <- counter + 1L
      all_rows[[counter]] <- make_row(doc, "P4_moral_diagnostic", alt$answer, alt$status, alt$error)
    }
    readr::write_csv(dplyr::bind_rows(all_rows), file.path(OUTPUT_DIR, "incremental_outputs_revised_role.csv"))
    readr::write_csv(dplyr::bind_rows(prompt_log), file.path(OUTPUT_DIR, "prompt_manifest_revised_role.csv"))
  }
  outputs <- dplyr::bind_rows(all_rows)
  message("Saved outputs and prompt manifest in: ", normalizePath(OUTPUT_DIR))
  print(table(outputs$stage, outputs$status))
  invisible(outputs)
}

results <- run_experiment()
