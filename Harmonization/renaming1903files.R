library(tidyverse)

norm <- \(x) str_remove_all(str_to_lower(stringi::stri_trans_general(x, "Latin-ASCII")), "[^a-z]") # cleans names 


# mapping (see 1903_mapping )
map <- tribble(
  ~old,                   ~new,
  "Bratsberg",            "Telemark",
  "Nedenes",              "Aust-Agder",
  "Jarlsberg og Larviks", "Vestfold",
  "Kristians",            "Oppland",
  "Lister og Mandals",    "Vest-Agder",
  "Nordre Bergenhus",     "Sogn og Fjordane",
  "Nordre Tronhjems",     "Nord-Trøndelag",
  "Søndre Bergenhus",     "Hordaland",
  "Romsdals",             "Møre og Romsdal",
  "Smaalenenes",          "Østfold",
  "Søndre Trondhjems",    "Sør-Trøndelag",
  "Stavanger",            "Rogaland",
  "Buskeruds", "Buskerud",
  "Hedemarkens", "Hedmark",
  "Nordlands", "Nordland", 
  "Tromso", "Troms"
) |> mutate(key = norm(old))

all_files <- list.files("CSV-Files", pattern = "\\.csv$", full.names = TRUE)

files <- tibble(path = all_files) |>
  mutate(fkey = norm(basename(path)), year = str_extract(basename(path), "\\d{4}")) |>
  cross_join(map) |>
  filter(str_detect(fkey, fixed(key))) |>
  mutate(new_path = file.path("1903", paste0(new, "_", year, ".csv")))

dir.create("1903", showWarnings = FALSE)
file.copy(files$path, files$new_path, overwrite = TRUE)
file.copy(setdiff(all_files, files$path), "1903", overwrite = TRUE)

list.files("1903")