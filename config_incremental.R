# # Chapter 1 incremental NPF experiment configuration
# # Never place API credentials in this file. Use ~/.Renviron:
# # OPENAI_API_KEY=your_key_here
# MODEL <- "gpt-4o-mini"
# TEMPERATURE <- 0
# API_TIMEOUT <- 90
# MAX_OUTPUT_TOKENS <- 1200
# PAUSE_SECONDS <- 1
# RUN_MORAL_COMPARISON <- TRUE
# DRY_RUN <- FALSE  # Change to FALSE only after inspecting prompts and source records

# NEWS_CSV <- "/Users/agnesnamyalo/Projects/ESA_DISCOURSE_PROJECT/CHAPTER_1/data/processed/wildlife_extracted_with_3154_journal.csv"
# CONGRESS_CSV <- "/Users/agnesnamyalo/Projects/ESA_DISCOURSE_PROJECT/CHAPTER_1/data/processed/congress_extracted_with_250.csv"
# OUTPUT_DIR <- "/Users/agnesnamyalo/Projects/ESA_DISCOURSE_PROJECT/CHAPTER_1/outputs/test/"
# NEWS_IDS <- c("3194344697", "2693184026", "2889115465", "2719602238", "2658045125")
# CONGRESS_IDS <- c(
#   "CREC-2018-11-13-pt1-PgH9497-3",
#   "CREC-2016-07-11-pt1-PgE1083-5",
#   "CREC-2017-08-08-pt1-PgH6591-7",
#   "CREC-2025-12-11-pt1-PgH5767-2",
#   "CREC-2015-03-17-pt1-PgH1668-6"
# )




# ============================================================
# CHAPTER 1: INCREMENTAL NPF EXPERIMENT CONFIGURATION
# ============================================================


library(httr)
library(jsonlite)
library(dplyr)
library(purrr)
library(readr)
library(stringr)


# 2. OPENAI API KEY
# Store your API key in ~/.Renviron:
# OPENAI_API_KEY=your_new_api_key_here

OPENAI_API_KEY <- trimws(Sys.getenv("OPENAI_API_KEY"))

if (!nzchar(OPENAI_API_KEY)) {
  stop(
    "OPENAI_API_KEY is missing. ",
    "Please configure it in ~/.Renviron or your terminal."
  )
}

# Ensure API functions using Sys.getenv() receive the same key.
Sys.setenv(OPENAI_API_KEY="")  #include it

cat("OpenAI API key detected successfully.\n")


# 3. MODEL SETTINGS

MODEL <- "gpt-4o-mini"

TEMPERATURE <- 0

API_TIMEOUT <- 90

MAX_OUTPUT_TOKENS <- 1200

PAUSE_SECONDS <- 1


# 4. EXPERIMENT OPTIONS

RUN_MORAL_COMPARISON <- TRUE

# TRUE  = Generate prompts without calling the API
# FALSE = Run actual LLM extraction

DRY_RUN <- FALSE


# 5. REPRODUCIBILITY

set.seed(42)


# 6. INPUT DATASETS

NEWS_CSV <- paste0(
  "/Users/agnesnamyalo/Projects/",
  "ESA_DISCOURSE_PROJECT/CHAPTER_1/",
  "data/processed/",
  "wildlife_extracted_with_3154_journal.csv"
)

CONGRESS_CSV <- paste0(
  "/Users/agnesnamyalo/Projects/",
  "ESA_DISCOURSE_PROJECT/CHAPTER_1/",
  "data/processed/",
  "congress_extracted_with_250.csv"
)


# 7. OUTPUT DIRECTORY

OUTPUT_DIR <- paste0(
  "/Users/agnesnamyalo/Projects/",
  "ESA_DISCOURSE_PROJECT/CHAPTER_1/",
  "outputs/test/"
)

if (!dir.exists(OUTPUT_DIR)) {
  dir.create(
    OUTPUT_DIR,
    recursive = TRUE,
    showWarnings = FALSE
  )
}


# 8. NEWS DOCUMENT IDENTIFIERS

NEWS_IDS <- c(
  "3194344697",
  "2693184026",
  "2889115465",
  "2719602238",
  "2658045125"
)


# 9. CONGRESSIONAL RECORD DOCUMENT IDENTIFIERS

CONGRESS_IDS <- c(
  "CREC-2018-11-13-pt1-PgH9497-3",
  "CREC-2016-07-11-pt1-PgE1083-5",
  "CREC-2017-08-08-pt1-PgH6591-7",
  "CREC-2025-12-11-pt1-PgH5767-2",
  "CREC-2015-03-17-pt1-PgH1668-6"
)


# 10. SAFE NULL OPERATOR

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0) {
    return(b)
  }
  a
}


# 11. VERIFY INPUT FILES

if (!file.exists(NEWS_CSV)) {
  stop("News dataset not found: ", NEWS_CSV)
}

if (!file.exists(CONGRESS_CSV)) {
  stop("Congress dataset not found: ", CONGRESS_CSV)
}


# 12. CONFIGURATION SUMMARY

cat("\n========== EXPERIMENT CONFIGURATION ==========\n")
cat("Model:", MODEL, "\n")
cat("Temperature:", TEMPERATURE, "\n")
cat("Max output tokens:", MAX_OUTPUT_TOKENS, "\n")
cat("API timeout:", API_TIMEOUT, "\n")
cat("Dry run:", DRY_RUN, "\n")
cat("Moral comparison:", RUN_MORAL_COMPARISON, "\n")
cat("News documents:", length(NEWS_IDS), "\n")
cat("Congress documents:", length(CONGRESS_IDS), "\n")
cat("Output directory:", OUTPUT_DIR, "\n")
cat("==============================================\n")
