library(rvest) # librARY TO SCRAPE
tab <- html_table(read_html("https://rhd.uit.no/matrikkel/sognnavn.html"))[[1]] # GETTING DATA 

write.csv(tab, "herrednumber.csv", row.names = FALSE, fileEncoding = "UTF-8")

df <- read.csv("herrednumber.csv")
