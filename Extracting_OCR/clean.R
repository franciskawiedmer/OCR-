# loading all necessary libraries 
library(readxl)
library(tidyverse)

# reading in 
process <- function(in_file, out_file) {
  if (grepl("\\.csv$", in_file, ignore.case = TRUE)) {
    encoding <- guess_encoding(in_file)$encoding[1]
    df <- read_csv(in_file, col_types = cols(.default = "c"), # takes all files in folder that end with .csv 
                   locale = locale(encoding = encoding))
  } else {
    df <- read_excel(in_file, col_types = "text")
  }
  df <- df %>% mutate(across(everything(), ~ enc2utf8(replace_na(.x, "")))) # force UTF-8 so æøå survive
  
  # functions 
  replace_text <- function(pattern, replacement, x) gsub(pattern, replacement, x, perl = TRUE)
  is_x <- function(x) grepl("^\\s*x\\s*$", x, ignore.case = TRUE)
  
  # x is the text it receives 
  clean <- function(x) {
    x <- replace_text("(?i)\\\\?operatorname\\s*\\{[^}]*\\}", " ", x) # removes OCR mistakes # math code wrongly asssigned 
    x <- replace_text("(?i)\\\\?\\bemptyset\\b", "\u00D8", x)
    x <- replace_text("(?i)\\\\?\\b(operatorname|mathrm|text|prime|[Il1]?dots)\\b", " ", x) # removes some left-over words 
    x <- replace_text("[\\\\{}$^_#]", " ", x)
    x <- replace_text("\\b(STATE|CONTROL)\\b", " ", x)
    x <- replace_text("[^A-Za-z\u00C0-\u024F0-9 .,;:!?()/&'\"-]", " ", x) # rmoeves math symbols 
    x <- replace_text("\\.{2,}|\u2026", " ", x) # trailing dots at the end 
    x <- replace_text("[ .]+$", "", x)
    trimws(replace_text("\\s{2,}", " ", x))
  }
  
  # running the clean function on every column with a loop 
  for (j in seq_along(df)) {
    df[[j]] <- clean(df[[j]]) # applying clean function 
  }
  
  if ("anmerkn" %in% names(df)) {
    df$anmerkn <- trimws(replace_text("(?i)beregnet\\s*\\(ikke fra ocr\\)", "", df$anmerkn)) # drop calc flag
  }
  
  if (ncol(df) >= 7) {
    df[[7]] <- clean(replace_text("[0-9]+", " ", df[[7]])) # removes digits from G 
  }
  
  ditto <- "^\\s*do\\s*\\.?\\s*$"
  for (i in 2:nrow(df)) {
    if (grepl(ditto, df$eier_bruker[i], ignore.case = TRUE)) {
      df$eier_bruker[i] <- df$eier_bruker[i - 1]
    }
  } # taking the thing from above loop in order to fill up do.
  
  # removes sogn headers (don't need them)
  owner   <- trimws(df$eier_bruker)
  n_words <- lengths(strsplit(owner, "\\s+"))
  is_sogn_header <- grepl("sogn\\.?\\)?$", owner, ignore.case = TRUE) &
    n_words <= 2 &
    !grepl("sognepr", owner, ignore.case = TRUE)
  df <- df[!is_sogn_header, ]
  
  # calculation of mark
  to_number <- function(x) {
    digits <- gsub("[^0-9]", "", trimws(as.character(x)))
    digits[!nzchar(digits)] <- "0"
    as.numeric(digits)
  }
  unread <- is_x(df$mark) | is_x(df$ore)
  df$markfinal <- ifelse(unread, NA, to_number(df$mark) + to_number(df$ore) / 100)
  
  # merging across rows 
  merge_wraps <- function(df) {
    is_blank <- function(col) {
      if (is.null(df[[col]])) return(rep(TRUE, nrow(df)))
      is.na(df[[col]]) | trimws(df[[col]]) == ""
    }
    is_wrap <- is_blank("brugs_no_raw") & is_blank("gaards_no_raw") &
      is_blank("mark") & is_blank("ore")
    text_cols <- c("gaardens_navn", "brugets_navn", "eier_bruker")
    
    for (i in which(is_wrap)) {
      j <- i - 1
      while (j >= 1 && is_wrap[j]) j <- j - 1
      if (j < 1) next
      
      for (col in text_cols) {
        above   <- trimws(df[[col]][j])
        current <- trimws(df[[col]][i])
        if (current == "") next
        
        if (grepl("[-\u00AC]$", above)) {
          df[[col]][j] <- paste0(sub("[-\u00AC]$", "", above), current)
        } else {
          df[[col]][j] <- trimws(paste(above, current))
        }
      }
    }
    df[!is_wrap, ]
  }
  
  df <- merge_wraps(df)
  
  # remove columns I do not need (Because they served as a check before )
  df <- df %>% select(-any_of(c("gaards_no_raw", "brugs_no_raw", "check"))) # dropping columns I do not need 
  
  # saving the file 
  write_excel_csv(df, out_file, na = "") # UTF-8 with BOM: Excel shows æøå correctly
  cat(basename(in_file), "->", nrow(df), "rows,", sum(is.na(df$markfinal)), "unread skyld\n")
  invisible(df)
}

files <- list.files("Excel", "\\.(xlsx?|csv)$", full.names = TRUE) # move Kristians_1904.csv into Excel/
files <- files[!grepl("^~\\$", basename(files))] # skip Excel lock files

dir.create("CSV-Files", showWarnings = FALSE)
for (path in files) {
  out <- file.path("CSV-Files", paste0(tools::file_path_sans_ext(basename(path)), ".csv"))
  try(process(path, out))
}

# saving all files 
check <- read.csv("CSV-Files\\Akershus_1903.csv")