# input : cadaster files in final files folder (callad cadater_final_REST)
# output: panel_land_inequality.csv (panel_file)

# loading library
library(tidyverse)

############### STEP 0: Read data and cleaning helpers ######################################
cadasters <- list.files("final files", "^cadaster_final_\\d{4}\\.csv$", full.names = TRUE) %>%# reads finel files 
  set_names(~ str_extract(basename(.x), "\\d{4}")) %>%
  map(~ read_csv(.x, col_types = cols(.default = "c")))

strip_tags <- function(x) {
  x <- gsub("(?<!\\S)/?b(?!\\S)", "", x, perl = TRUE) # strip tag function from before 
  trimws(gsub("\\s+", " ", x))
}

clean_name <- function(x) {
  x <- strip_tags(x)
  ave(x, str_remove_all(str_to_lower(x), "[^a-z\u00e0-\u024f]"), FUN = \(v) names(which.max(table(v))))
}


############### STEP 1: Functions  for Inequality ######################################################################
# normalize owner names
# str_to_lower => creates lower case 
# replaces character is not a letter, nordic letter(u00e0-\u024f), or space  => this removes OCR junk
# str_squish removes spaces at the beginning 
# example: H. Pedersen becomes h pedersen 
key  <- function(x) str_squish(str_replace_all(str_to_lower(x), "[^a-z\u00e0-\u024f ]", " ")) 

# function for Gini 
# x <- sort(x) sorts land value from smallest to largest 
# n<- lenght (x) counts the owners 
# assigning weights 2 * seq_len(n) - n - 1 instead of pairs for computational power => land gaps are added up between every pair of farmers 
gini <- function(x) { x <- sort(x); n <- length(x); sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x)) } 

# example 
x <- runif(500) # random land values                                                                      
g1 <- sum(abs(outer(x, x, "-"))) / (2 * length(x)^2 * mean(x)) # comparing all pairs 
s <- sort(x); n <- length(s); g2 <- sum((2 * seq_len(n) - n - 1) * s) / (n * sum(s))   # weighted version
all.equal(g1, g2)     # both results are the same 


# function for top share 
# sorting owners from large to small (sort)
# p*length(x) => how many owners are in the top group? 
# pmin(pmax()) => how much of each owner counts towards the top group 
# sum calculates the land inside the top and divides it by land 
top  <- function(x, p) { x <- sort(x, TRUE); sum(pmin(pmax(p * length(x) - seq_along(x) + 1, 0), 1) * x) / sum(x) }

### Function for do. 
ditto <- function(d, cols) d %>%
  group_by(herred_1838) %>% # stay inside one herred, never borrow from another
  mutate(across({{ cols }}, ~ if_else(key(.x) %in% "do", NA, coalesce(.x, "")))) %>%  
  fill({{ cols }}) %>%                             # NA takes the value from the row above
  ungroup()                                        # remove grouping

### try function on an example
ex2 <- tibble(herred_1838 = c("Trøgstad", "Trøgstad", "Trøgstad", "Askim", "Askim"),
              eier_bruker = c("Johan Iversen", "do.", "Ole Hansen", "do.", "Hans Jensen"),
              markfinal   = c(15.68, 4.42, 7.77, 2.10, 3.50))
ex2 %>%
  ditto(eier_bruker)

# first do. becomes Johan Iversen, while second do. is empty (not borrowing from different herred)



################### Step 2: Split owners ##############################################################################
split_owners <- function(d) {
  if ("EIER1_FORNAVN" %in% names(d)) {                                  # logic 2 (1838): three owner pairs
    d <- d %>%
      ditto(matches("^EIER\\d_")) %>%
      mutate(eier = str_c(EIER1_FORNAVN, " ", EIER1_ENAVN, " og ",
                          EIER2_FORNAVN, " ", EIER2_ENAVN, " og ",
                          EIER3_FORNAVN, " ", EIER3_ENAVN))
  } else if ("Fornavn_eier" %in% names(d)) {                            # logic 3 (1886): first name + surname
    d <- d %>%
      ditto(c(Fornavn_eier, Etternavn_eier)) %>%
      mutate(eier = str_c(Fornavn_eier, " ", Etternavn_eier))
  } else {                                                              # logic 1 (1903, 1950): one text
    d <- d %>%
      ditto(eier_bruker) %>%
      mutate(eier = eier_bruker)
  }
  d %>%
    mutate(owner = map(eier, \(x) {
      p <- key(str_split_1(coalesce(x, ""), regex(",|\\s+og\\s+", ignore_case = TRUE)))
      p <- p[!p %in% c("", "og")]
      m <- which(str_detect(p, " "))
      for (i in which(!str_detect(p, " "))) {
        j <- m[m > i][1]
        if (!is.na(j)) p[i] <- paste(p[i], word(p[j], -1))
      }
      p
    }),
    value = markfinal / lengths(owner)) %>%
    unnest(owner)
}
ex1838 <- tibble(herred_1838 = "Trøgstad",
                 EIER1_FORNAVN = c("Ole", "Lars"), EIER1_ENAVN = c("Hansen", "do."),
                 EIER2_FORNAVN = c("Hans", NA),    EIER2_ENAVN = c("Berg", NA),
                 EIER3_FORNAVN = NA,               EIER3_ENAVN = NA,
                 markfinal = c(10, 5))
ex1838
ex1886 <- tibble(herred_1838 = "Trøgstad",
                 Fornavn_eier = c("Johan", "Peter"), Etternavn_eier = c("Iversen", "do."),
                 markfinal = c(15.68, 4.42))
ex1903 <- tibble(herred_1838 = "Trøgstad",
                 eier_bruker = c("Hans og Aug. Christiansen og H.Pedersen", "Kristian og Anders Larssønner", "do."),
                 markfinal = c(8.45, 10.30, 2.00))

ex1838 %>% split_owners() %>% select(owner, value)
ex1886 %>% split_owners() %>% select(owner, value)
ex1903 %>% split_owners() %>% select(owner, value)

################ Step 4: Creating Panel Data ####################################################
# test it on an exAMPLE
### try panel on an example
ex3 <- list(
  "1838" = tibble(cadasters_name = "Smaalenenes_amt_1838",
                  herred_1838   = c("Trøgstad", "Trøgstad", "Askim"),
                  EIER1_FORNAVN = c("Ole", "Lars", "Anton"), EIER1_ENAVN = c("Hansen", "Gulbrandsen", "Berg"),
                  EIER2_FORNAVN = c("Hans", NA, NA),         EIER2_ENAVN = c("Berg", NA, NA),
                  EIER3_FORNAVN = NA,                        EIER3_ENAVN = NA,
                  markfinal     = c("10.00", "3.09", "7.44")),
  "1903" = tibble(cadasters_name = "Smaalenenes_amt_1903",
                  herred_1838   = c("Trøgstad", "Trøgstad", "Trøgstad", "Askim", "Askim"),
                  eier_bruker   = c("Aug. og Svend Olsen", "Magnus Olsen", "Magnus Olsen", "Hans Jensen", "do."),
                  markfinal     = c("7.54", "0.67", "0.98", "2.10", "3.50")))


RESULTEXAMPLE <- ex3 %>%    # taking the example cadasters
  imap(\(d, year) d %>%   # each cadaster with its year
         mutate(year = .env$year, markfinal = parse_number(markfinal)) %>% # add year, markfinal as number
         split_owners() %>%  # one row per owner with its value
         select(year, cadasters_name, herred_1838, owner, value)) %>%   # keep the shared columns
  list_rbind() %>%   # all years in one table
  mutate(amt = str_replace_all(str_remove(cadasters_name, "_\\d{4}$"), "_", " "),
         municipality = str_squish(herred_1838)) %>% # clean amt and herred names
  group_by(year, amt, municipality, owner) %>%
  summarise(value = sum(value, na.rm = TRUE), .groups = "drop") %>%  # total land per owner
  filter(value > 0) %>% 
  group_by(year, amt, municipality) %>%
  summarise(land_gini = gini(value), # inequality per herred and year
            top1      = top(value, .01),
            top10     = top(value, .10), .groups = "drop") %>%
  mutate(year = factor(year, levels = c("1838", "1886", "1903", "1950"))) %>% # year order
  pivot_wider(names_from = year, values_from = c(land_gini, top1, top10), names_expand = TRUE) # one row per herred




panel <- cadasters %>%
  imap(\(d, year) d %>%
         mutate(across(everything(), strip_tags),
                year = .env$year, markfinal = parse_number(markfinal)) %>%
         split_owners() %>%
         select(year, cadasters_name, herred_1838, owner, value),
       .progress = "Cadasters") %>%
  list_rbind() %>%
  mutate(amt = clean_name(str_replace_all(str_remove(cadasters_name, "_\\d{4}$"), "_", " ")),
         municipality = clean_name(herred_1838)) %>%
  group_by(year, amt, municipality, owner) %>%
  summarise(value = sum(value, na.rm = TRUE), .groups = "drop") %>%
  filter(value > 0) %>%
  group_by(year, amt, municipality) %>%
  summarise(land_gini = gini(value),
            top1      = top(value, .01),
            top10     = top(value, .10), .groups = "drop") %>%
  mutate(year = factor(year, levels = c("1838", "1886", "1903", "1950"))) %>%
  pivot_wider(names_from = year, values_from = c(land_gini, top1, top10), names_expand = TRUE) %>%
  select(municipality, amt,
         starts_with("land_gini"), starts_with("top1_"), starts_with("top10"))


################### Step 5: Save panel data ##############################################
write_excel_csv(panel, "panel_land_inequality.csv")  # saving data as .csv file 
check <- read.csv("panel_land_inequality.csv")


