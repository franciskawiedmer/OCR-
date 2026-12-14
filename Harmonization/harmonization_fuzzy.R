########## 0: libraries #############
# input : folders 1838, 1886, 1903, 1950, herrednumber.csv, mapping.xlsx
# output: final files/cadaster_final_YEAR.csv
library(tidyverse)
library(readxl)

########## 1: remove Overført, Overføres rows from 1903 files ##########################################
for (f in list.files("1903", "\\.csv$", full.names = TRUE)) {
  read_csv(f, col_types = cols(.default = "c")) %>%
    filter(!str_detect(coalesce(eier_bruker, ""), regex("^\\s*overf", ignore_case = TRUE))) %>%
    group_by(herred) %>%
    fill(gaards_no) %>% # fills up gaards_no
    group_by(herred, gaards_no) %>%
    fill(gaardens_navn) %>% # fills up gaardens_navn
    ungroup() %>%
    write_excel_csv(f, na = "")
}

########## 3: herred names for 1838 and 1886 from herrednumber.csv ###########################################
files <- list.files(c("1838", "1886", "1903", "1950"), pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)

# all four years in one table (column year), so every step is written only once
df <- map(files, read_csv, col_types = cols(.default = "c")) %>%
  set_names(files) %>%
  bind_rows(.id = "file") %>%
  mutate(year = str_sub(file, 1, 4))

wm <- read.csv("herrednumber.csv") %>%
  rename(herred_wm = Herred) %>%
  select(-Sogn, -Fylkesnavn) %>%
  mutate(Komm.nr = as.integer(Komm.nr),
         herred_wm = if_else(Komm.nr == 1039, "Herad", herred_wm)) %>%  # "Herred" would be removed in step 4
  add_row(Komm.nr = 604L, herred_wm = "Kongsberg") %>%                 # 604 is not in herrednumber.csv
  distinct(Komm.nr, .keep_all = TRUE)

df <- df %>%
  mutate(Komm.nr = as.integer(if_else(year %in% c("1838", "1886"), herred, NA_character_))) %>%
  left_join(wm, by = "Komm.nr") %>%
  mutate(herred = if_else(year %in% c("1838", "1886"), herred_wm, herred)) %>%
  select(-herred_wm)

########## 4: harmonize to 1838 units ########################################
mapping <- read_excel("mapping.xlsx") %>%
  mutate(`Splits and Merges` = str_replace(`Splits and Merges`, "Hølen Vestby", "Hølen, Vestby")) %>% # adds comma
  separate_rows(`Splits and Merges`, sep = ",") # gives each herred its own row

# exact matching on cleaned names (keys); fuzzy matching is the fallback further down
# the key makes sure spelling is ok
lookup <- mapping %>%
  transmute(fylke_key = Thing, herred_key = `Splits and Merges`, herred_1838 = str_trim(`Base Unit`)) %>%
  mutate(across(c(fylke_key, herred_key), ~ .x %>% str_to_lower() %>% str_replace_all("aa", "å") %>%
                  str_remove_all("\\(.*?\\)|\\*") %>% str_remove_all("\\bherred\\b") %>% str_remove_all("[^a-zæøå]"))) %>%
  filter(herred_key != "") %>%
  distinct(fylke_key, herred_key, .keep_all = TRUE)

# follows chains (Hegra -> Øvre Stjørdal -> Stjørdalen); in a loop (Svelvik <-> Strømm) it picks one name
final <- character(nrow(lookup))
for (i in seq_len(nrow(lookup))) {
  hk <- lookup$herred_key[i]
  keys <- character()
  bases <- character()
  repeat {
    nxt <- lookup$herred_1838[lookup$fylke_key == lookup$fylke_key[i] & lookup$herred_key == hk][1]
    if (is.na(nxt) || hk %in% keys) break
    keys <- c(keys, hk)
    bases <- c(bases, nxt)
    hk <- nxt %>% str_to_lower() %>% str_replace_all("aa", "å") %>%
      str_remove_all("\\(.*?\\)|\\*") %>% str_remove_all("\\bherred\\b") %>% str_remove_all("[^a-zæøå]")
  }
  final[i] <- if (hk %in% keys) min(bases[match(hk, keys):length(bases)]) else tail(bases, 1)
}
lookup <- lookup %>% mutate(herred_1838 = final)

df <- df %>%
  mutate(herred = herred %>% str_remove_all("(?<!\\S)/?b(?!\\S)") %>% str_squish(),
         fylke_key = file %>% basename() %>% str_remove("\\.csv$") %>% str_remove_all("[0-9_]"),
         herred_key = herred) %>%
  mutate(across(c(fylke_key, herred_key), ~ .x %>% str_to_lower() %>% str_replace_all("aa", "å") %>%
                  str_remove_all("\\(.*?\\)|\\*") %>% str_remove_all("\\bherred\\b") %>% str_remove_all("[^a-zæøå]")))

# fuzzy string matching: an unknown herred name becomes the closest known name in the same county
known <- bind_rows(
  mapping %>% transmute(fylke_key = Thing, name = str_trim(`Splits and Merges`)),
  mapping %>% transmute(fylke_key = Thing, name = str_trim(`Base Unit`))) %>%
  mutate(fylke_key = fylke_key %>% str_to_lower() %>% str_replace_all("aa", "å") %>%
           str_remove_all("\\(.*?\\)|\\*") %>% str_remove_all("\\bherred\\b") %>% str_remove_all("[^a-zæøå]")) %>%
  bind_rows(df %>% filter(year %in% c("1838", "1886")) %>% distinct(fylke_key, name = herred)) %>%
  mutate(herred_key = name %>% str_to_lower() %>% str_replace_all("aa", "å") %>%
           str_remove_all("\\(.*?\\)|\\*") %>% str_remove_all("\\bherred\\b") %>% str_remove_all("[^a-zæøå]")) %>%
  filter(!is.na(herred_key), herred_key != "") %>%
  distinct(fylke_key, herred_key, .keep_all = TRUE)

max_dist <- 0.15 # share of letters that may differ (0 = exact matching only)

fuzzy_log <- df %>%
  distinct(fylke_key, herred, herred_key) %>%
  filter(!is.na(herred_key), herred_key != "") %>%
  anti_join(known, by = c("fylke_key", "herred_key")) %>%
  inner_join(known, by = "fylke_key", suffix = c("", "_known"), relationship = "many-to-many") %>%
  mutate(d = map2_dbl(herred_key, herred_key_known, ~ adist(.x, .y)[1]) / pmax(nchar(herred_key), nchar(herred_key_known))) %>%
  group_by(fylke_key, herred) %>%
  slice_min(d, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  filter(d <= max_dist) %>%
  select(fylke_key, herred, herred_fuzzy = name)

# check: every fuzzy match that was made (please read through this list)
View(fuzzy_log)

df <- df %>%
  left_join(fuzzy_log, by = c("fylke_key", "herred")) %>%
  mutate(herred = coalesce(herred_fuzzy, herred),
         herred_key = herred %>% str_to_lower() %>% str_replace_all("aa", "å") %>%
           str_remove_all("\\(.*?\\)|\\*") %>% str_remove_all("\\bherred\\b") %>% str_remove_all("[^a-zæøå]")) %>%
  left_join(lookup, by = c("fylke_key", "herred_key")) %>%
  mutate(herred_1838 = coalesce(herred_1838, herred) %>%
           str_remove(regex("\\bherred\\b", ignore_case = TRUE)) %>% str_squish())

########## 5: add cadaster name #######################################
df <- df %>%
  mutate(cadasters_name = file %>% basename() %>% str_remove("\\.csv$") %>%
           str_replace_all("_", " ") %>% str_remove_all("[0-9]") %>% str_squish())

########## 6: manual name fixes compared to herrednumber.csv and wikipedia ####################################
fixes <- tribble(
  ~old,  ~new, ~county,
  "Onsø", "Onsøy",NA,
  "Setskogen","Høland","Akershus",
  "Nittedal",  "Nittedalen", "Akershus",
  "Eidsvoll",  "Eidsvold",  NA,
  "Hurdal",  "Hurdalen", "Akershus",
  "Aadalen",   "Ytre Aadalen","Buskerud",
  "Nedre Eker",    "Nedre Eiker", "Buskerud",
  "Sandeherred",  "Sands", "Vestfold",
  "Sannidal (Sandøkedal)", "Sannikedal","Telemark",
  "Gransherred","Gransherad",NA,
  "Vegårshei",  "Vegaarsheien",  NA,
  "Dypvåg",  "Dybvaag",   "Aust-Agder",
  "Øyestad",  "Øiestad",  NA,
  "Landvik", "Landvig", "Aust-Agder",
  "Hornnes og Iveland","Hornes", NA,
  "Tveit",   "Tveid", "Vest-Agder",
  "Sirdal","Ground", NA,
  "Edø",  "Edøy", NA,
  "Ørland",  "Ørlandet", NA,
  "Øvre Stjørdal",  "Hegra", "Nord-Trøndelag",
  "Rødøy",  "Radøy",  "Nordland",
  "Andøya (Dverberg)", "Dverberg","Nordland",
  "Opdal", "Nore", "Buskerud",
  "Røken", "Røyken", "Buskerud",
  "Ovre Eker", "Øvre Eiker", "Buskerud",
  "Øvre Eker", "Øvre Eiker", "Buskerud",
  "Eidskogen", "Eidskog", "Hedmark",
  "Lille-Elvedalen", "Alvdal", "Hedmark",
  "Løiten", "Løten", "Hedmark",
  "Nes, Hedmark", "Nes", "Hedmark",
  "Ovre Rendalen", "Øvre Rendal", "Hedmark",
  "Tønset", "Tynset", "Hedmark",
  "Nøtterø", "Nøtterøy", "Vestfold",
  "Tolgen", "Tolga", "Hedmark",
  "Fane", "Fana", "Hordaland",
  "Askøen", "Askøy", "Hordaland",
  "Orkedalen", "Orkdal", "Sør-Trøndelag",
  "Nordre Audal", "Nord-Aurdal", "Oppland",
  "Søndre Aurdal", "Sør-Aurdal", "Oppland",
  "Strinden", "Strinda", "Sør-Trøndelag",
  "Ibbestad", "Ibestad", "Troms",
  "Hevne", "Hemne", "Sør-Trøndelag",
  "Nordre Fron", "Nord-Fron", "Oppland",
  "Kvinnherred", "Kvinnherad", "Hordaland",
  "Vaage", "Vågå", "Oppland",
  "Meldalen", "Meldal", "Sør-Trøndelag",
  "Øvre Rendalen", "Øvre Rendal", "Hedmark",
  "Vefsen", "Vefsn", "Nordland",
  "Maalselven", "Målselv", "Troms",
  "Kvam", "Vikør (Kvam)", "Hordaland",
  "Eigersund", "Egersund", "Rogaland",
  "Austervold", "Austevoll", "Hordaland",
  "Fjeld", "Fjell", "Hordaland",
  "Fuse", "Fusa", "Hordaland",
  "Haalandsdalen", "Fusa", "Hordaland",
  "Herlø", "Herdla", "Hordaland",
  "Mäsfjorden", "Masfjorden", "Hordaland",
  "Sveen", "Sveio", "Hordaland",
  "Ullensyang", "Ullensvang", "Hordaland",
  "Varaldsø", "Strandebarm", "Hordaland",
  "Frænen", "Fræna", "Møre og Romsdal",
  "Veø", "Veøy", "Møre og Romsdal",
  "Vold", "Volda",  "Møre og Romsdal",
  "Sunnylven", "Synnylven", "Møre og Romsdal",
  "Vartdal", "Ulstein", "Møre og Romsdal",
  "Grip", "Kvernes", "Møre og Romsdal",
  "Aasgaard", "Stangvik", "Møre og Romsdal",
  "Akerø", "Sør-Aukra", "Møre og Romsdal",
  "Bolsø", "Bolsøy", "Møre og Romsdal",
  "Eresfjord og Vistdalen", "Eresfjord og Vistdal",  "Møre og Romsdal",
  "Halse", "Halsa", "Møre og Romsdal",
  "Herø", "Herøy i Møre og Romsdal",  "Møre og Romsdal",
  "Norddalen", "Norddal" ,"Møre og Romsdal",
  "Rindalen", "Rindal", "Møre og Romsdal",
  "Sandø", "Sandøy", "Møre og Romsdal",
  "Stordalen", "Stranda", "Møre og Romsdal",
  "Stranden", "Stranda", "Møre og Romsdal",
  "Strømsneset", "Straumsnes","Møre og Romsdal",
  "Beitstaden", "Beitstad", "Nord-Trøndelag",
  "Beitstäden" ,"Beitstad", "Nord-Trøndelag",
  "Frosten", "Frosta","Nord-Trøndelag",
  "Hegre", "Hegra", "Nord-Trøndelag",
  "Hølandet", "Grong", "Nord-Trøndelag",
  "Hustad", "Inderøy", "Nord-Trøndelag",
  "Klingen", "Klinga", "Nord-Trøndelag",
  "Leksviken", "Leksvik", "Nord-Trøndelag",
  "Levanger", "Frol", "Nord-Trøndelag",
  "Meraker", "Meråker", "Nord-Trøndelag",
  "Mosviken", "Mosvik", "Nord-Trøndelag",
  "Nærø", "Nærøy",  "Nord-Trøndelag",
  "Ogndalen", "Ogndal",  "Nord-Trøndelag",
  "Overhallen", "Overhalla", "Nord-Trøndelag",
  "Snaasen", "Snåsa", "Nord-Trøndelag",
  "Vikten", "Vikna", "Nord-Trøndelag",
  "Værdalen", "Verdal", "Nord-Trøndelag",
  "Ytterøen", "Ytterøy", "Nord-Trøndelag",
  "Øvre Stjørdal", "Stjørdal", "Nord-Trøndelag",
  "Beiara", "Beiarn", "Nordland",
  "Bindalen", "Bindal", "Nordland",
  "Folden", "Nordfolden", "Nordland",
  "Hatfjelldalen", "Hattfjelldal",  "Nordland",
  "Herøy", "Herøy i Nordland", "Nordland",
  "Ledingen", "Steigen", "Nordland",
  "Kjerringøy", "Nordfolden", "Nordland",
  "Nordfold – Kjerringøy", "Nordfolden", "Nordland",
  "Kjeringøy", "Nordfolden", "Nordland",
  "Saltdalen", "Saltdal", "Nordland",
  "Tysfjorden", "Tysfjord", "Nordland",
  "Valberg", "Borge i Lofoten", "Nordland",
  "Velfjorden", "Velfjord", "Nordland",
  "Etnedal", "Nord-Aurdal", "Oppland",
  "Etnedalen", "Nord-Aurdal", "Oppland",
  "Lesje", "Lesja", "Oppland",
  "Nordre Aurdal",  "Nord-Aurdal", "Oppland",
  "Skiaaker", "Skjåk", "Oppland",
  "Søndre Fron", "Sør-Fron", "Oppland",
  "Ø. Gausdal", "Østre Gausdal", "Oppland",
  "Øier", "Øyer", "Oppland",
  "Østre Slidre", "Øystre Slidre", "Oppland" ,
  "Aakre", "Skudenes", "Rogaland",
  "Finnøy", "Finnø", "Rogaland",
  "Gjestal", "Gjesdal", "Rogaland",
  "Hielmeland", "Hjelmeland", "Rogaland",
  "Rennesøy", "Rennesø", "Rogaland",
  "Askvold", "Askvoll", "Sogn og Fjordane",
  "Daviken", "Davik", "Sogn og Fjordane",
  "Søkkelven", "Sykkylven", "Møre og Romsdal",
  "Tingvold", "Tingvoll", "Møre og Romsdal",
  "Tusteren", "Tustna", "Møre og Romsdal",
  "Ulvundeidet", "Øksendal", "Møre og Romsdal",
  "Valsøfjorden", "Aure", "Møre og Romsdal",
  "Volden", "Volda", "Møre og Romsdal",
  "Øksendalen", "Øksendal", "Møre og Romsdal",
  "Ørsten", "Ørsta", "Møre og Romsdal",
  "Øyslebø og Laudal", "Øislebø og Laudal", "Vest-Agder",
  "Ovre Siredalen", "Siredalen", "Vest-Agder",
  "Øvre Siredalen", "Siredalen", "Vest-Agder",
  "Øislebø",  "Øislebø og Laudal", "Vest-Agder",
  "Undal", "Nordre Undal", "Vest-Agder",
  "Randøsund", "Oddernes", "Vest-Agder",
  "Holum", "Holme",  "Vest-Agder",
  "Hitterø", "Nes og Hitterø",  "Vest-Agder",
  "Halse og Harkmark", "Halsaa og Hartmark", "Vest-Agder",
  "Halsaá og Hartmark", "Halsaa og Hartmark", "Vest-Agder",
  "Gyland", "Bakke",  "Vest-Agder",
  "Grindum", "Bjelland og Grindum", "Vest-Agder",
  "Fede", "Kvinesdal", "Vest-Agder",
  "Bjelland og Grindheim (Bjelland og Grindum)",  "Bjelland og Grindum", "Vest-Agder",
  "Engerdal", "Engerdalen", "Hedmark",
  "Nordre Odalen", "Nord-Odal", "Hedmark",
  "Sollien", "Sollia", "Hedmark",
  "Stor-Elvedalen", "Stor-Elvdal", "Hedmark",
  "Søndre Odalen", "Sør-Odal", "Hedmark",
  "Ytre Rendalen", "Ytre Rendal", "Hedmark",
  "Aasane", "Åsane", "Hordaland",
  "Austevold", "Austevoll", "Hordaland",
  "Eid og Voll", "Eid i 15", "Møre og Romsdal",
  "Gjemnes", "Kvernes",  "Møre og Romsdal",
  "Molde by", "Molde",  "Møre og Romsdal",
  "Ore", "Øre", "Møre og Romsdal",
  "Sundalen", "Sunndal",  "Møre og Romsdal",
  "Sunnelven", "Synnylven",  "Møre og Romsdal",
  "Surendalen", "Surnadal",  "Møre og Romsdal",
  "Sylte", "Vestnes", "Møre og Romsdal",
  "Aasene", "Åsane", "Hordaland",
  "Molde By", "Molde", "Møre og Romsdal",
  "Vannelven", "Vanylven", "Møre og Romsdal",
  "Vartdalstranden", "Ulstein", "Møre og Romsdal",
  "Vermundvik","Namsos", "Nord-Trøndelag",
  "Inderøen", "Inderøy","Nord-Trøndelag",
  "Namdalseidet", "Namdalseid", "Nord-Trøndelag",
  "Forsand", "Sandnes", "Rogaland",
  "Klepp", "Klep", "Rogaland",
  "Nedstrand", "Nerstrand", "Rogaland",
  "Eid", "Eid i 14", "Sogn og Fjordane",
  "Hornindalen", "Hornindal", "Sogn og Fjordane",
  "Indre Holmedal", "Fjaler", "Sogn og Fjordane",
  "Indviken", "Innvik", "Sogn og Fjordane",
  "Jostedalen", "Jostedal",  "Sogn og Fjordane",
  "Kirkebø", "Kyrkjebø", "Sogn og Fjordane",
  "Lyster", "Luster",  "Sogn og Fjordane",
  "Ytre Holmedal", "Fjaler", "Sogn og Fjordane",
  "Aa", "Åfjord", "Sør-Trøndelag",
  "Budalen", "Budal", "Sør-Trøndelag",
  "Buviken", "Buvik", "Sør-Trøndelag",
  "Børsen", "Skaun",  "Sør-Trøndelag",
  "Børseskognen", "Skaun",  "Sør-Trøndelag",
  "Gjeitestranden", "Geitastrand", "Sør-Trøndelag",
  "Haltdalen", "Holtålen", "Sør-Trøndelag",
  "Leinstranden", "Leinstrand", "Sør-Trøndelag",
  "Lensviken", "Lensvik", "Sør-Trøndelag",
  "Opdal", "Oppdal", "Sør-Trøndelag",
  "Orlandet", "Ørlandet", "Sør-Trøndelag",
  "Rissen", "Rissa", "Sør-Trøndelag",
  "Soknedalen", "Soknedal", "Sør-Trøndelag",
  "Stadsbygden", "Stadsbygd", "Sør-Trøndelag",
  "Tilder", "Tiller",  "Sør-Trøndelag",
  "Tydalen", "Tydal", "Sør-Trøndelag",
  "Bamble", "Stathelle","Telemark",
  "Bolkesjø", "Notodden", "Telemark",
  "Hollen", "Holla", "Telemark",
  "Sauherad", "Saude", "Telemark",
  "Siljan", "Slemdal", "Telemark",
  "Kvenangen", "Skjervøy", "Troms",
  "Trangy", "Bjarkøy", "Troms" ,
  "Lista", "Farsund", "Vest-Agder",
  "Tjømø", "Tjøme", "Vestfold",
  "Idd", "Id", "Østfold",
  "Hitteren", "Hemne", "Sør-Trøndelag",
  "Hølandet", "Hølonda", "Sør-Trøndelag",
  "Sørfjord", "Ullsfjord", "Troms",
  "Urskog", "Aurskog", "Akershus", 
  "Austre Moland", "Østre Moland", "Aust-Agder",
  "Os", "Os i Hordaland", "Hordaland",
  "Edøy", "Smøla", "Møre og Romsdal",
  "Fering", "Hurdalen", "Akershus",
  "Sands", "Sandar", "Vestfold", 
  "Krødsherred", "Sigdal", "Buskerud",
  "Ytre Aadalen", "Norderhov(Norderhoug)", "Buskerud",
  "Kongsberg", "Sandsvær", "Buskerud"
)

fixes <- fixes %>%
  mutate(county = county %>% str_to_lower() %>% str_replace_all("aa", "å") %>%
           str_remove_all("\\(.*?\\)|\\*") %>% str_remove_all("\\bherred\\b") %>% str_remove_all("[^a-zæøå]"))

df <- df %>% mutate(herred_1838 = herred_1838 %>% str_remove_all("(?<!\\S)/?b(?!\\S)") %>% str_squish())

for (i in seq_len(nrow(fixes))) {
  hit <- which(df$herred_1838 %in% c(fixes$old[i], fixes$new[i]) & (is.na(fixes$county[i]) | df$fylke_key == fixes$county[i]))
  df$herred_1838[hit] <- fixes$new[i]
}

########## 7: map the fixed names back to 1838 again ####################################
df <- df %>%
  mutate(herred_key = herred_1838 %>% str_to_lower() %>% str_replace_all("aa", "å") %>%
           str_remove_all("\\(.*?\\)|\\*") %>% str_remove_all("\\bherred\\b") %>% str_remove_all("[^a-zæøå]")) %>%
  left_join(lookup, by = c("fylke_key", "herred_key"), suffix = c("", "_map")) %>%
  mutate(herred_1838 = coalesce(herred_1838_map, herred_1838),
         herred_key = herred_1838 %>% str_to_lower() %>% str_replace_all("aa", "å") %>%
           str_remove_all("\\(.*?\\)|\\*") %>% str_remove_all("\\bherred\\b") %>% str_remove_all("[^a-zæøå]")) %>%
  select(-herred_1838_map)

########## 8: one spelling per herred (Aaseral / Åseral -> the most common one) ####################################
name_ref <- df %>%
  filter(!is.na(herred_1838)) %>%
  count(fylke_key, herred_key, herred_1838, sort = TRUE) %>%
  distinct(fylke_key, herred_key, .keep_all = TRUE) %>%
  select(fylke_key, herred_key, name_ref = herred_1838)

df <- df %>%
  left_join(name_ref, by = c("fylke_key", "herred_key")) %>%
  mutate(herred_1838 = coalesce(name_ref, herred_1838)) %>%
  select(-name_ref)

########## 9: last hand fixes (run last, so nothing overwrites them) ####################################
df <- df %>%
  mutate(herred_1838 = if_else(herred_1838 %in% c("", "Herred", "herred") & fylke_key == "vestagder", "Herad", herred_1838),
         herred_1838 = if_else(herred_1838 %in% "Oddenes", "Oddernes", herred_1838),
         herred_1838 = if_else(herred_1838 %in% "Ground", "Bakke", herred_1838))

df <- df %>%
  mutate(cadasters_name = case_when(
    Komm.nr %in% 980 ~ "Aust-Agder",                        # Aaseral -> Hornnes og Iveland (Aust-Agder)
    Komm.nr %in% 1550 ~ "Møre og Romsdal",
    Komm.nr %in% 1873 ~ "Nordland",
    Komm.nr %in% 1640 ~ "Sør-Trøndelag",
    year == "1838" & Komm.nr %in% 1111 ~ "Rogaland",        # Torvastad
    year == "1838" & Komm.nr %in% 1503 ~ "Møre og Romsdal", # Kvernes
    year == "1886" & Komm.nr %in% 194 ~ "Østfold",          # Moss
    cadasters_name %in% "Vest-Agder" & herred_1838 %in% "Vestre Moland" ~ "Aust-Agder", # Vestre Moland lies in Aust-Agder
    cadasters_name %in% "Nord trøndelag" ~ "Nord-Trøndelag",
    TRUE ~ cadasters_name),
    herred_1838 = case_when(
      Komm.nr %in% 980 ~ "Hornnes og Iveland",                # Aaseral -> Hornnes og Iveland (Aust-Agder)
      Komm.nr %in% 1550 ~ "Bud",
      Komm.nr %in% 1873 ~ "Andøya (Dverberg)",
      Komm.nr %in% 1640 ~ "Røros",
      year == "1838" & Komm.nr %in% 1111 ~ "Torvastad",       # Torvastad
      year == "1838" & Komm.nr %in% 1503 ~ "Kvernes",         # Kvernes
      Komm.nr %in% 819 ~ "Holla",                             # Holla
      year == "1886" & Komm.nr %in% 194 ~ "Moss",             # Moss
      year == "1903" & eier_bruker %in% "Dr. Doderlein" & is.na(herred_1838) ~ "Oslo", # manually checking
      year == "1903" & str_detect(herred_1838, regex("^enebakk", ignore_case = TRUE)) ~ "Enebak",
      year == "1903" & herred_1838 %in% "Vossestranden" ~ "Voss",
      herred_1838 %in% "Vemundvik" ~ "Vermundvik",
      herred_1838 %in% "Årdal i Sogn og Fjordane" ~ "Årdal",
      herred_1838 %in% "Bø i Vesterålen" ~ "Bø",
      herred_1838 %in% "Borge i Lofoten" ~ "Borge",
      herred_1838 %in% "Herøy i Møre og Romsdal" ~ "Herøy",
      herred_1838 %in% "Eid i 14" ~ "Eid",
      herred_1838 %in% "Jelse" ~ "Jelsa",
      herred_1838 %in% "Hornes" & cadasters_name %in% "Aust-Agder" ~ "Hornnes og Iveland",
      herred_1838 %in% "Vestre Molad" ~ "Vestre Moland",
      herred_1838 %in% "Os" & cadasters_name %in% "Hordaland" ~ "Os i Hordaland",
      herred_1838 %in% "Edøy" & cadasters_name %in% "Møre og Romsdal" ~ "Smøla",
      herred_1838 %in% "Vang" & cadasters_name %in% "Oppland" ~ "Vang i Oppland",
      herred_1838 %in% "Høyland" & cadasters_name %in% "Rogaland" ~ "Høiland",
      herred_1838 %in% "Heddal" & cadasters_name %in% "Telemark" ~ "Hitterdal",
      herred_1838 %in% "Saude" & cadasters_name %in% "Telemark" ~ "Sauda",
      herred_1838 %in% "Stathelle" & cadasters_name %in% "Telemark" ~ "Bamle",
      herred_1838 %in% "Farsund" & cadasters_name %in% "Vest-Agder" ~ "Vanse",
      herred_1838 %in% "Nes og Hidra" & cadasters_name %in% "Vest-Agder" ~ "Nes og Hitterø",
      herred_1838 %in% "Nord-Audnedal" & cadasters_name %in% "Vest-Agder" ~ "Nordre Undal",
      herred_1838 %in% "Siredalen" & cadasters_name %in% "Vest-Agder" ~ "Bakke",
      herred_1838 %in% "Halsaa og Hartmark" & cadasters_name %in% "Vest-Agder" ~ "Mandal",
      herred_1838 %in% "Mosterø" & cadasters_name %in% "Rogaland" ~ "Moster",
      herred_1838 %in% "Krødsherred" & cadasters_name %in% "Buskerud" ~ "Sigdal",
      herred_1838 %in% "Ytre Aadalen" & cadasters_name %in% "Buskerud" ~ "Norderhov(Norderhoug)",
      herred_1838 %in% "Kongsberg" & cadasters_name %in% "Buskerud" ~ "Sandsvær",
      TRUE ~ herred_1838)) %>%
  filter(!(year == "1886" & is.na(herred_1838) & is.na(Komm.nr) & is.na(Etternavn_eier) & is.na(Fornavn_eier) & is.na(eier_bruker)))

############ checking validity ####################################
all_names <- df %>%
  filter(!is.na(herred_1838)) %>%
  count(cadasters_name, herred_1838, year) %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0)

########## 11: save data (keeps the needed columns) #######################################
# Komm.nr = original herred number from the 1838 and 1886 sources (kept for reference, not used for matching)
dir.create("final files", showWarnings = FALSE)


# save data in new final files folder 
df %>% filter(year == "1838") %>%
  select(herred_1838, Komm.nr, starts_with("EIER"), markfinal, cadasters_name) %>%
  write_excel_csv("final files/cadaster_final_1838.csv", na = "")
df %>% filter(year == "1886") %>%
  select(herred_1838, Komm.nr, Etternavn_eier, Fornavn_eier, eier_bruker, markfinal, cadasters_name) %>%
  write_excel_csv("final files/cadaster_final_1886.csv", na = "")
df %>% filter(year == "1903") %>%
  select(herred_1838, eier_bruker, markfinal, cadasters_name) %>%
  write_excel_csv("final files/cadaster_final_1903.csv", na = "")
df %>% filter(year == "1950") %>%
  select(herred_1838, eier_bruker, markfinal, cadasters_name) %>%
  write_excel_csv("final files/cadaster_final_1950.csv", na = "")
