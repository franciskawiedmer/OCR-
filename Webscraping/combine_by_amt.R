# combining the data by amt
in_dir  <- "matrikkel_1950_ocr_format"
out_dir <- "matrikkel_1950_ocr_format_csv"
dir.create(out_dir, showWarnings = FALSE)

files <- list.files(in_dir, "\\.csv$", recursive = TRUE, full.names = TRUE)
amt   <- basename(dirname(files))

for (county in unique(amt)) {
  data <- do.call(rbind, lapply(files[amt == county], read.csv, colClasses = "character",
                                check.names = FALSE, fileEncoding = "UTF-8-BOM"))
  write.csv(data, file.path(out_dir, paste0(county, "_1950.csv")),
            row.names = FALSE, fileEncoding = "UTF-8")
}

# check whether it worked 
akershus <- read.csv("matrikkel_1950_ocr_format_csv/Akershus_1950.csv", fileEncoding = "UTF-8")
head(akershus)
unique(akershus$herred) # looks good 

# check another one 
ostfold <- read.csv("matrikkel_1950_ocr_format_csv/Østfold_1950.csv", fileEncoding = "UTF-8")
head(ostfold)
unique(ostfold$herred) # looks good