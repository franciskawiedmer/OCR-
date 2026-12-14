

################################### for 1886 #########################################################################
# reading in 1886 files 
library(readxl)

files_1886 <- list.files("1886", "\\.xlsx?$", full.names = TRUE, ignore.case = TRUE)
data_1886  <- lapply(files_1886, read_excel, col_types = "text")
names(data_1886) <- basename(files_1886)

sapply(data_1886, dim)

# make a harmonization of the col-names
rename_1886 <- c(KNR = "herred", SOGN = "sogn", GNR = "gaards_no", BNR = "brugs_no",
                 GNAVN = "gaardens_navn", BNAVN = "brugets_navn", ANM = "anmerkn",
                 MARK = "mark", ORE = "ore")

txt <- function(x) if (is.null(x)) "" else trimws(ifelse(is.na(x), "", x))# empty cells are "" instead of NA 
num <- function(x) { v <- suppressWarnings(as.numeric(sub(",", ".", txt(x)))); ifelse(is.na(v), 0, v) }

harmonize <- function(d) {
  d   <- as.data.frame(d)
  up  <- toupper(names(d))
  hit <- up %in% names(rename_1886)
  names(d)[hit] <- unname(rename_1886[up[hit]])
  
  first <- d[[names(d)[up == "FORNAVN_EIER"][1]]]
  last  <- d[[names(d)[up == "ETTERNAVN_EIER"][1]]]
  d$eier_bruker <- trimws(paste(txt(first), txt(last))) # takes the names together 
  d$markfinal   <- num(d$mark) + num(d$ore) / 100 # calculates mark and ore 
  d
}

data_1886 <- lapply(data_1886, harmonize)

names(data_1886[[1]]) # check for all names 



# saving data 
out <- "1886_ocr_format"
dir.create(out, showWarnings = FALSE)

for (f in names(data_1886)) {
  name <- sub("^[0-9]+[ _.-]*", "", sub("\\.xlsx?$", ".csv", f, ignore.case = TRUE))
  con  <- file(file.path(out, name), "w", encoding = "UTF-8")
  writeLines("\ufeff", con, sep = "")
  write.csv(data_1886[[f]], con, row.names = FALSE)
  close(con)
  cat(f, "->", name, nrow(data_1886[[f]]), "rows\n")
}

################################ for 1838 ##############################################################
# reading in 1838 files
library(readxl)

files_1838 <- list.files("1838", "\\.xlsx?$", full.names = TRUE, ignore.case = TRUE)
data_1838  <- lapply(files_1838, read_excel, col_types = "text")
names(data_1838) <- basename(files_1838)

sapply(data_1838, dim)

# renaming columns based on harmonization 
rename_1838 <- c(KNR = "herred", NMNR = "gaards_no", GNAVN = "gaardens_navn",
                 BNAVN = "brugets_navn", ANM = "anmerkn", DEC_SKILL = "markfinal")

txt  <- function(x) if (is.null(x)) "" else trimws(ifelse(is.na(x), "", x))
name <- function(first, last) trimws(paste(txt(first), txt(last)))

harmonize_1838 <- function(d) {
  d <- as.data.frame(d)
  names(d) <- toupper(names(d)) # makes everything upper case 
  
  owners <- cbind(name(d$EIER1_FORNAVN, d$EIER1_ENAVN),
                  name(d$EIER2_FORNAVN, d$EIER2_ENAVN),
                  name(d$EIER3_FORNAVN, d$EIER3_ENAVN))
  d$eier_bruker <- apply(owners, 1, function(x) paste(x[x != ""], collapse = " og ")) # uses og to different between the owners 
  
  hit <- names(d) %in% names(rename_1838)
  names(d)[hit] <- unname(rename_1838[names(d)[hit]])
  d
}

data_1838 <- lapply(data_1838, harmonize_1838)

names(data_1838[[1]])

# save files 
out <- "1838_ocr_format"
dir.create(out)

for (f in names(data_1838)) {
  name <- sub("^[0-9]+[ _.-]*", "", sub("\\.xlsx?$", ".csv", f, ignore.case = TRUE))
  con  <- file(file.path(out, name), "w", encoding = "UTF-8")
  writeLines("\ufeff", con, sep = "")
  write.csv(data_1838[[f]], con, row.names = FALSE)
  close(con)
  cat(f, "->", name, nrow(data_1838[[f]]), "rows\n")
}