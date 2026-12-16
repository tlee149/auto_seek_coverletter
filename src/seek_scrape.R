# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # 
# Project/Title: 
# Author: 
# Date: 
# Version: 
# Description: 
# Notes: 
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

# Set Up ------------------------------------------------------------- ----
# Clear Environment and Console -------------------------------------------
rm(list = ls())
cat("\014")

# Select and Install Packages ---------------------------------------------
# Install and load required packages
for(pkg in c(
  "dplyr",
  "ggplot2",
  "janitor",
  "tidyr",
  "this.path",
  "httr2",
  "rvest",
  "stringr",
  "jsonlite",
  "ellmer",
  "rmarkdown",
  "tinytex"
)){
  # If package is not installed, install it
  if(!pkg %in% installed.packages()){
    install.packages(pkg)
  }
  
  # If package is not loaded, load it
  if(!pkg %in% loadedNamespaces()){
    library(pkg, character.only = T)
  }
}

tinytex::install_tinytex()

# Set Working Directory ---------------------------------------------------
# setwd("~") # Home directory
setwd(paste0(this.dir(), "/..")) # Set working directory as the parent folder of the folder that this file is in

# Custom Functions --------------------------------------------------- ----
# Read line for interactive/non-interactive sessions
smart_readline = function(prompt = ""){
  # 1. RStudio Interactive Mode
  if (interactive() && requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    # Pops up a dialog box that forces script execution to pause
    input <- rstudioapi::showPrompt(title = "User Input Required", message = prompt)

    # If the user clicks "Cancel", it returns NULL. We convert that to an empty string.
    if (is.null(input)) return("")
    return(input)

    # 2. Standard Interactive Mode (Terminal/Base R GUI)
  } else if(interactive()){
    return(readline(prompt))

    # 3. Non-interactive / Script Mode (e.g., running via Rscript)
  } else {
    cat(prompt)
    con = file("stdin")
    on.exit(close(con))
    input = readLines(con, n = 1, warn = FALSE)
    return(input)
  }
}

# Scrape data from Seek job advertisement
scrape_seek_job <- function(url) {
  # 1. Request the page using a standard browser User-Agent
  res <- httr::GET(
    url,
    httr::add_headers(
      `User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120.0.0.0 Safari/537.36",
      `Accept-Language` = "en-AU,en;q=0.9"
    )
  )
  
  httr::stop_for_status(res)
  page <- read_html(httr::content(res, as = "text", encoding = "UTF-8"))
  
  # 2. Extract Job Title, Employer, and Job Description via DOM attributes
  job_title <- page |>
    html_element('[data-automation="job-detail-title"]') |>
    html_text2()
  
  employer <- page |>
    html_element('[data-automation="advertiser-name"]') |>
    html_text2()
  
  job_description <- page |>
    html_element('[data-automation="jobAdDetails"]') |>
    html_text2()
  
  # 3. Extract "Posted Xd ago" text and convert to numeric days
  posted_text <- page |>
    html_elements("span") |>
    html_text2() |>
    stringr::str_subset("^Posted\\s+") |>
    dplyr::first()
  
  days_ago <- dplyr::case_when(
    is.na(posted_text) ~ NA_real_,
    stringr::str_detect(posted_text, stringr::regex("just now|m ago|h ago|today", ignore_case = TRUE)) ~ 0,
    stringr::str_detect(posted_text, stringr::regex("\\d+\\+?d ago", ignore_case = TRUE)) ~ 
      as.numeric(stringr::str_extract(posted_text, "\\d+")),
    TRUE ~ NA_real_
  )
  
  # 4. Fallback to embedded JSON-LD structured data if any field is missing
  if (is.na(job_title) || is.na(employer) || is.na(job_description) || is.na(days_ago)) {
    ld_scripts <- page |>
      html_elements('script[type="application/ld+json"]') |>
      html_text()
    
    for (script in ld_scripts) {
      parsed <- tryCatch(fromJSON(script, simplifyVector = FALSE), error = function(e) NULL)
      if (!is.null(parsed) && identical(parsed$`@type`, "JobPosting")) {
        if (is.na(job_title) && !is.null(parsed$title)) {
          job_title <- parsed$title
        }
        if (is.na(employer) && !is.null(parsed$hiringOrganization$name)) {
          employer <- parsed$hiringOrganization$name
        }
        if (is.na(job_description) && !is.null(parsed$description)) {
          # Strip HTML tags from JSON-LD description if present
          job_description <- parsed$description |>
            read_html() |>
            html_text2()
        }
        if (is.na(days_ago) && !is.null(parsed$datePosted)) {
          posted_date <- as.Date(substr(parsed$datePosted, 1, 10))
          days_ago <- as.numeric(Sys.Date() - posted_date)
        }
      }
    }
  }
  
  # Clean up extra whitespace/line breaks in the description
  if (!is.na(job_description)) {
    job_description <- stringr::str_squish(job_description)
  }
  
  # Return structured output
  data.frame(
    url = url,
    job_title = job_title,
    employer = employer,
    job_description = job_description,
    days_ago = days_ago,
    stringsAsFactors = FALSE
  )
}

# Generate Cover Letter with fallbacks
run_with_fallback <- function(
    prompt,
    pdfs,
    sys_prompt,
    models = good_models # Default is just all the available and relevant (e.g., text, reasoning, etc.) models
){
  old_max_tries <- getOption("ellmer_max_tries")
  options(ellmer_max_tries = 1)
  on.exit(options(ellmer_max_tries = old_max_tries), add = TRUE)
  
  for (m in models) {
    res <- tryCatch({
      ch <- ellmer::chat_google_gemini(
        system_prompt = sys_prompt,
        model = m
      )
      out <- do.call(ch$chat, c(list(prompt), pdfs))
      message("Succeeded with model: ", m)
      out
    }, error = function(e) {
      message("Model ", m, " failed: ", conditionMessage(e))
      NULL
    })
    if (!is.null(res)) return(res)
  }
  stop("All fallback models failed.")
}

# Generate Cover Letter with fallbacks
run_with_fallback <- function(
    prompt,
    pdfs = list(),
    sys_prompt,
    models = good_models
) {
  old_max_tries <- getOption("ellmer_max_tries")
  options(ellmer_max_tries = 1L)
  on.exit(options(ellmer_max_tries = old_max_tries), add = TRUE)
  
  # Ensure pdfs is a list of inputs/content objects prepared once
  if (!is.list(pdfs)) {
    pdfs <- as.list(pdfs)
  }
  
  # Optional: convert raw file paths to ellmer PDF content once
  prepared_pdfs <- lapply(pdfs, function(x) {
    if (is.character(x) && length(x) == 1L && file.exists(x)) {
      ellmer::content_pdf_file(x)
    } else {
      x
    }
  })
  
  chat_args <- c(list(prompt), prepared_pdfs, list(echo = "none"))
  
  for (m in models) {
    res <- tryCatch({
      ch <- ellmer::chat_google_gemini(
        system_prompt = sys_prompt,
        model = m
      )
      out <- do.call(ch$chat, chat_args)
      message("Succeeded with model: ", m)
      out
    }, error = function(e) {
      message("Model ", m, " failed: ", conditionMessage(e))
      NULL
    })
    
    if (!is.null(res)) {
      return(res)
    }
  }
  
  stop("All fallback models failed.")
}

# User-Defined Arguments --------------------------------------------- ----
# Seek URLs
# # Prompt user for list of Seek URLs
uda_urls = smart_readline("Seek job URLs (delimit URLs with a space): ")

# # Clean list
# # # Split (delimited with a space)
seek_urls = unlist(strsplit(uda_urls," "))
# # # Remove empty elements
seek_urls = seek_urls[seek_urls != ""]

# # Validity check
# # # Identify which URL element is not a Seek job URL
index_non_seek = !grepl("^https://au.seek.com/job/", seek_urls, ignore.case = TRUE)
if(any(index_non_seek)){
  cat(
    paste0(
      "At least one URL has been identified as not being a Seek job URL. Please do not include the following URL(s) and try again:\n",
      paste0(seek_urls[index_non_seek], sep = "\n")
    )
  )
  
  stop("Non-Seek job URL found.")
}

# Set Gemini API key in .Reviron file
# # You can verify if the API key is correct here: usethis::edit_r_environ()
# # Prompt user for API key
uda_gemini_api_key = smart_readline("Gemini/Google API key: ")

# # Add API key to .Renviron file
renviron_path <- file.path(Sys.getenv("HOME"), ".Renviron")
# Append GEMINI_API_KEY=<value> (do not wrap in braces unless literal braces are intended)
cat(sprintf("GEMINI_API_KEY=%s\n", uda_gemini_api_key), file = renviron_path, append = TRUE)

# # Read the R environment found in 'renviron_path'
readRenviron(renviron_path)



# Define your preferred models hierarchy (from most preferred to least)
# # To see all models and their pricing:
# # # Note: If all pricing columns are NA, that means the model is an internal or restricted model
# # # Note: Check Google's official deprecation docs to see which models have been retired/disabled
# ellmer::models_google_gemini()
model_preference_hierarchy =
  c(
    "gemini-4-carbon",
    "gemini-4-neon",
    "gemini-4-hydrogen",
    "gemini-4-argon",
    "gemini-3.8-flash",
    "gemini-flash-latest",
    "gemini-3.7-flash",
    "gemini-3.1-pro-preview",
    "gemini-pro-latest",
    "gemini-3.1-pro-preview-customtools",
    "gemini-3.6-flash",
    "gemini-3.5-flash",
    "gemini-3-flash-preview",
    "gemini-2.5-pro",
    "gemini-3.5-flash-lite",
    "gemini-flash-lite-latest",
    "gemini-2.5-flash",
    "gemini-3.1-flash-lite",
    "gemini-2.5-flash-lite",
    "gemini-robotics-er-2-preview",
    "gemini-3.1-flash-lite-preview",
    "gemini-omni-1.2-flash",
    "gemini-omni-1.1-flash",
    "gemini-omni-flash-preview"
  )

# Explicit model exclusion: Identify which models you want to explicitly exclude (will supercede 'model_preference_hierarchy')
model_exclusion = c(
  ""
)

# Load Data ---------------------------------------------------------- ----
# Load system instructions for LLM
sys_instructions = paste(readLines(paste0(getwd(), "/assets/system_prompt.txt"), warn = FALSE), collapse = "\n")

# Load attachments for LLM
pdf_ellmer_cv = ellmer::content_pdf_file(paste0(getwd(), "/assets/cv.pdf"))
pdf_ellmer_coverletter = ellmer::content_pdf_file(paste0(getwd(), "/assets/cover_letter.pdf"))

# Scrape Seek Data --------------------------------------------------- ----
# Pre-Processing ----------------------------------------------------------
# Remove parameters from URL
seek_urls =
  unlist(
    lapply(
      seek_urls,
      function(x){
        strsplit(x, "\\?")[[1]][1]
      }
    )
  )

# Keep unique URLs only
seek_urls = unique(seek_urls)

# Processing --------------------------------------------------------------
# Initialise results table
results_seek_scrape = data.frame()

# Scrape all URLs
for(i in 1:length(seek_urls)){
  results_seek_scrape = rbind(
    results_seek_scrape,
    scrape_seek_job(seek_urls[i])
  )
  
  # If there is only one URL or the i-th iteration is the last one, don't sleep
  if(length(seek_urls) == 1 | i == length(seek_urls)){
  } else {
    # Sleep for a random number between 10 and 15
    Sys.sleep(runif(1, min = 10, max = 15))
  }
}

# Reorder jobs from oldest to most recent. Prioritises older job postings first so that the preferred models are used for those first
results_seek_scrape =
  dplyr::arrange(results_seek_scrape, desc(days_ago))

# Create Cover Letter Content ---------------------------------------- ----
# Pre-Processing ----------------------------------------------------------
# Get all models available to your API key or endpoint:
available_models =
  sub(
    "^models/",
    "",
    sapply(
      # Filter to models that support generateContent
      Filter(
        \(m) "generateContent" %in% unlist(m$supportedGenerationMethods),
        httr2::resp_body_json(
          httr2::req_perform(
            httr2::req_url_query(
              httr2::request("https://generativelanguage.googleapis.com/v1beta/models"),
              key = Sys.getenv("GEMINI_API_KEY")
            )
          )
        )$models
      )
      , `[[`, "name"
    )
  )

# Filter available_models models for relevant models
good_models <-
  available_models[
    # Keep only standard text/reasoning/flash models (exclude TTS, image, audio, etc.)
    !grepl("(-tts|-image|lyria|nano-banana|transcribe|computer-use|antigravity|deep-research|gemma-4)", available_models)
  ]

# Create model fallback list that:
# # Keeps models that are found in both 'model_preference_hierarchy' and 'good_models', and
# # Orders the preference order of 'model_preference_hierarchy' first
fallback_list <-
  # unique models
  unique(
    c(
      # list model preference hierarcy first
      intersect(
        model_preference_hierarchy,
        good_models
      ),
      # add remaining models
      good_models
    )
  )

# # Remove explicitly excluded models (supercedes 'model_preference_hierarchy')
excluded_clean <- model_exclusion[!is.na(model_exclusion) & nzchar(model_exclusion)]
fallback_list <- setdiff(fallback_list, excluded_clean)

# Processing --------------------------------------------------------------
# Create folder in export
folder_name <- format(Sys.time(), "%Y%m%d%H%M%S")
dir_path <- file.path(getwd(), "export", folder_name)
dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)

# Create Cover Letters
for(i in 1:nrow(results_seek_scrape)){
  # Only process jobs that are still active
  if(!is.na(results_seek_scrape$job_title[i])){
    # Load your job description text
    job_ad <- paste0(
      results_seek_scrape$job_title[i], " at ", results_seek_scrape$employer[i], ": ",
      results_seek_scrape$job_description[i]
    )
    
    # Generate Cover Letter
    response <- run_with_fallback(
      prompt = job_ad,
      # attachments
      pdfs = list(
        pdf_ellmer_cv,
        pdf_ellmer_coverletter
      ),
      sys_prompt = sys_instructions,
      models = fallback_list
    )
    
    # View cover letter
    # response %>% cat
    
    # 1. Normalize line endings and split the text into individual lines
    # Convert Windows/CRLF ("\r\n") line breaks to standard Unix ("\n") first,
    # coerce `response` to a single string, and split into a character vector of lines.
    raw_text <- gsub("\r\n", "\n", paste(as.character(response), collapse = "\n"), fixed = TRUE)
    lines <- unlist(strsplit(raw_text, "\n", fixed = TRUE))
    
    # 2. Insert a LaTeX vertical spacer after line 1 and after the 4th-last line
    # Using `\vspace{\baselineskip}` forces visible vertical spacing in the PDF
    # rather than relying on an empty line alone.
    spacer <- "\n\\vspace{\\baselineskip}\n"
    n <- length(lines)
    
    # Require at least 4 lines so that `n - 3` is at least index 1
    if (n >= 4) {
      # Insert after the 4th-last line first so later insertion at index 1
      # does not shift the target position
      lines <- append(lines, spacer, after = n - 3)
      # Insert after the 1st line
      lines <- append(lines, spacer, after = 1)
    }
    
    # Reassemble the modified lines back into a single string
    text_content <- paste(lines, collapse = "\n")
    
    # 3. Define the R Markdown YAML header for PDF output via XeLaTeX
    # Sets 12pt font size and specifies Times New Roman as the main font.
    yaml_header <- "---
output:
  pdf_document:
    latex_engine: xelatex
fontsize: 12pt
mainfont: \"Times New Roman\"
---

"
    
    # 4. Write the combined YAML header and body text to a temporary .Rmd file
    temp_rmd <- tempfile(fileext = ".Rmd")
    writeLines(paste0(yaml_header, text_content), con = temp_rmd)
    
    # 5. Render the temporary .Rmd file into the target PDF
    # `quiet = TRUE` suppresses standard Pandoc/LaTeX console output during rendering.
    rmarkdown::render(
      input = temp_rmd,
      output_file = paste0(gsub("https://au.seek.com/job/", "", results_seek_scrape$url[i]), ".pdf"), # use Seek job ID as file name
      output_dir = dir_path,
      quiet = TRUE
    )
  }
}
