# reading in 1950 files
files_1950 <- list.files("matrikkel_1950", "\\.csv$", recursive = TRUE, full.names = TRUE)
data_1950  <- lapply(files_1950, read.csv, colClasses = "character",
                     fileEncoding = "UTF-8-BOM", check.names = FALSE)
names(data_1950) <- sub("^matrikkel_1950/", "", files_1950)

sapply(data_1950, dim)

# renaming 1950 columns based on harmonization pdf 
rename_1950 <- c(herad = "herred", gaard_nr = "gaards_no", bruk_nr = "brugs_no",
                 gaard_name = "gaardens_navn", bruk_name = "brugets_navn",
                 owner = "eier_bruker", comment = "anmerkn")

grab <- function(x, unit) { # removs words in column called skyld
  x[is.na(x)] <- ""
  m   <- regexpr(paste0("\\d+(?=\\s*", unit, ")"), x, perl = TRUE)
  out <- rep(NA_real_, length(x))
  out[m > 0] <- as.numeric(regmatches(x, m))
  out
}

harmonize_1950 <- function(d) {
  hit <- names(d) %in% names(rename_1950)
  names(d)[hit] <- unname(rename_1950[names(d)[hit]])
  
  d$mark      <- grab(d$skyld, "mark") # uses grap function there 
  d$ore       <- grab(d$skyld, "[øo]re")
  d$markfinal <- rowSums(cbind(d$mark, d$ore / 100), na.rm = TRUE)
  d$markfinal[is.na(d$mark) & is.na(d$ore)] <- NA
  d
}

data_1950 <- lapply(data_1950, harmonize_1950)

# saving 1950 files
out <- "matrikkel_1950_ocr_format"

for (f in names(data_1950)) {
  path <- file.path(out, f)
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  con <- file(path, "w", encoding = "UTF-8")
  writeLines("\ufeff", con, sep = "")
  write.csv(data_1950[[f]], con, row.names = FALSE)
  close(con)
  cat(f, nrow(data_1950[[f]]), "rows\n")
}
