# input : cadaster in folder final files (cadaster_final_year)
# output: panel_women_inequality.csv (panel_file)


library(tidyverse)

############### STEP 0: Read data and cleaning helpers ######################################
df1838 <- read_csv("final files/cadaster_final_1838.csv", col_types = cols(.default = "c")) # readin gin as character = makre sure it is kept exactly the same way
df1886 <- read_csv("final files/cadaster_final_1886.csv", col_types = cols(.default = "c"))
df1903 <- read_csv("final files/cadaster_final_1903.csv", col_types = cols(.default = "c"))
df1950 <- read_csv("final files/cadaster_final_1950.csv", col_types = cols(.default = "c"))
cadasters <- list(`1838` = df1838, `1886` = df1886, `1903` = df1903, `1950` = df1950)

############### Step 1: Defining basic functions for calculation later on  ##################################################
key  <- function(x)
  str_squish(str_replace_all(str_to_lower(x), "[^a-zà-ɏ ]", " "))
#?str_squish #removes extra spaces
# str_to_lower => everything becomes lowerscale ole hansen
# str_resplace_all covers nordic letters, commas and dots becomes spaces
# functions are in package tidyverse


### Function for do.
ditto <- function(d, cols) d %>% # data frame = d, cols = > columns
  group_by(herred_1838) %>% # stay inside one herred, never borrow from another!!!!!!!!!!!!
  mutate(across({{ cols }}, ~ if_else(key(.x) %in% "do", NA, coalesce(.x, "")))) %>%  # checking whether it actually says do or do. or Do (regardless of spelling using the key function defined before)
  # actual NA values become ""
  # calls that are do. become NA
  fill({{ cols }}) %>%  # NA values are filled up with the value from above now ()
  ungroup()   # remove grouping

### try function on an example
ex2 <- tibble(herred_1838 = c("Trøgstad", "Trøgstad", "Trøgstad", "Askim", "Askim", NA),
              eier_bruker = c("Johan Iversen", "do.", "Ole Hansen", "do.", "Hans Jensen", NA),
              markfinal   = c(15.68, 4.42, 7.77, 2.10, 3.50, NA))
ex2 %>%
  ditto(eier_bruker)



### splitting owners based on names
# there are three logics (because three different types of data based on the years)
split_owners <- function(d) {
  if ("EIER1_FORNAVN" %in% names(d)) {   # logic 2 (1838): three owner pairs # actually having the seperation already
    d <- d %>%
      ditto(matches("^EIER\\d_")) %>%
      mutate(eier = str_c(EIER1_FORNAVN, " ", EIER1_ENAVN, " og ",
                          EIER2_FORNAVN, " ", EIER2_ENAVN, " og ",
                          EIER3_FORNAVN, " ", EIER3_ENAVN))
  } else if ("Fornavn_eier" %in% names(d)) {   # logic 3 (1886): first name and surname
    d <- d %>%
      ditto(c(Fornavn_eier, Etternavn_eier)) %>%
      mutate(eier = str_c(Fornavn_eier, " ", Etternavn_eier))
  } else {      # logic 1 (1903, 1950): one text # because only eier_bruker column available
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
    value = markfinal / lengths(owner)) %>% # splitting up markfinal accordingly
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

################Step 2: Gender multiple functions  ####################################
first_name <- function(name) tolower(sub("^[^[:alpha:]]*([[:alpha:]]+).*", "\\1", trimws(coalesce(name, ""))))

# rule-based approach: Function 1
# based on datter endings
is_woman <- function(name) {
  if_else(str_detect(coalesce(name, ""),
                     regex("\\B(datter|dotter|dtr)s?\\b|\\benke(fru)?\\b", ignore_case = TRUE)),
          1L, NA_integer_)
}

# example
test <- c("Kristian Gundersen",
          "Oleane Kristensdtr.",
          "Randi Amundsdatter",
          "G. Pedersens enke",
          "Ole Hansen, enkemand",
          "Kommunen",
          NA)
data.frame(name = test, woman = is_woman(test))


# Function 2
# use the gender data package
# use genderdata package in R
# choose method: napp (North Atlantic Population Project)
# more details here: https://github.com/lmullen/genderdata/blob/master/R/gender-data.R
# With Data from Germany, Iceland, Norway, and Sweden from 1801 to 1910 which is method <- "napp"
library(gender)
#install.packages("remotes")
#remotes::install_github("lmullen/genderdata")
library(genderdata)
# is theremor to this?
is_woman_pack <- function(name, year = 1903) {
  first <- first_name(name)
  g <- gender(unique(first[nzchar(first)]), years = year, method = "napp", countries = "Norway")
  if_else(g$gender[match(first, g$name)] == "female", 1L, 0L)
}

test <- c("Kristian Gundersen", "Maren Olsen", "Karen Hansen", "Ole Torsen", "Kommunen", NA)
data.frame(name = test, woman = is_woman_pack(test))


# Function 3
# use name list for male and female names
# downloaded from Nordic-Name-Data https://github.com/stcoats/Nordic-Name-Data
# description: These are names assigned to females or to males with 80% or greater probability, according to frequency information aggregated from Nordic statistical offices.
# important to cite: Coats, Steven. (2019). Language choice and gender in a Nordic social media corpus. Nordic Journal of Linguistics 42(1).
read_names <- function(f) { v <- tolower(trimws(readLines(f, encoding = "UTF-8"))); v[nzchar(v)] }
fem_list  <- read_names("Norway_female_names.txt")
male_list <- read_names("Norway_male_names.txt")

gender_list <- function(name, fem = fem_list, male = male_list) {
  first <- first_name(name)
  ifelse(first %in% fem & !first %in% male, 1L, # woman = 1
         ifelse(first %in% male & !first %in% fem, 0L, NA_integer_)) # male = 0, and unknown is NA (or a name in both lsits )
}
test <- c("Kristian Gundersen", "Maren Olsen", "Thv. Hansen", "Kommunen", NA)
data.frame(name = test, woman = gender_list(test))

# Function 4
# world gender name dictionary 2.0
# downloaded from here: https://tind.wipo.int/record/49408?ln=en&v=zip
# original name: "wgnd_2_0_name-gender-code.csv"
wgnd <- read_csv("wipo.csv") %>% filter(code == "NO", wgt >= 0.9)
head(wgnd)

gender_wgnd <- function(name) gender_list(name, fem = wgnd$name[wgnd$gender == "F"], male = wgnd$name[wgnd$gender == "M"])

test <- c("Kristian Gundersen", "Maren Olsen", "Aagot Hansen", "Thv. Hansen", "Kommunen", NA)
data.frame(name = test, woman = gender_wgnd(test))

# Function 5
# indicator of whether it is a person or not ()
check <- read_csv("final files/cadaster_final_1950.csv", col_types = cols(.default = "c"))
unique(check$eier_bruker)
# bank and kommune that could be indications
is_institution <- function(name) {
  name <- coalesce(name, "")
  as.integer(str_detect(name, regex("\\w*bank(en|s)?\\b|\\w*fabrik\\w*|\\b(kommune|herred)\\w*", ignore_case = TRUE)))
}

test <- c("Kristian Gundersen", "Askim Sparebank", "Trøgstad Kommune",
          "Askim Herred", "Moss Papirfabrik", "Karen Hansen", NA, "Høvik Lærvarefabrik", "A/S Løkeberg Lervarefabrikk")
tibble(name = test, institution = is_institution(test))


#################### Step 3: Combined Functions ####################################################
# Priority:
# is_woman > is_woman_pack > gender_list >  world gender name dictionary 2.0 > is_institution
# if the entry does not have the same result across all functions ====  flag as uncertain
# final file: top10_1950, womenshare_1837, womenshare_1886, womenshare _1903, womenshare _1950

combine_gender <- function(name, year) {
  u <- unique(name)
  tibble(f1 = is_woman(u),
         f2 = is_woman_pack(u, year = min(year, 1910)),
         f3 = gender_list(u),
         f4 = gender_wgnd(u),
         institution = if_else(is.na(u), NA_integer_, is_institution(u))) %>%
    mutate(woman     = if_else(institution == 1L | is.na(u), NA_integer_, coalesce(f1, f2, f3, f4)),
           uncertain = as.integer(institution == 0L &
                                    pmax(f1, f2, f3, f4, na.rm = TRUE) != pmin(f1, f2, f3, f4, na.rm = TRUE))) %>%
    slice(match(name, u))
}
test <- c("Randi Amundsdatter", "Maren Olsen", "Kristian Gundersen",
          "Aagot Hansen", "Askim Sparebank", "Trøgstad Kommune", NA, "Maren Olsen")
tibble(name = test) %>%
  mutate(combine_gender(name, 1903))

unique(check$markfinal)

# application from functions from before
results <- cadasters %>%
  imap(\(d, yr) d %>%
         mutate(markfinal = as.numeric(markfinal)) %>% # make sure it is numeric
         split_owners() %>%  # use split_owners function
         mutate(combine_gender(owner, as.integer(yr))), # combine_gender function from before
       .progress = "Processing cadasters")     # adding progress bar
head (check)

womenshare <- results %>%
  bind_rows(.id = "year") %>%
  filter(!is.na(woman)) %>%
  group_by(municipality = herred_1838, amt = cadasters_name, year) %>%
  summarise(womenshare = sum(value[woman == 1], na.rm = TRUE) / sum(value, na.rm = TRUE),
            .groups = "drop") %>%
  pivot_wider(names_from = year, values_from = womenshare, names_prefix = "womenshare_")


write_csv(womenshare, "panel_women_inequality.csv") # ssaving results
final <- read.csv("panel_women_inequality.csv")