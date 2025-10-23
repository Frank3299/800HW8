#install.packages("gbifdb")
library(gbifdb)
library(dplyr)    # for using dplyr style

gbif_conn <- gbif_remote()

gbif_conn <- gbif_remote(backend = "duckdb", bucket = "gbif-open-data-us-east-1")

# Suppose we want occurrences of a species in a country after 2000:
tbl <- gbif_conn %>%
  filter(species == "Danaus plexippus",
         countrycode == "US",
         year > 2000) %>%
  select(species, countrycode, decimallatitude, decimallongitude, eventdate) %>%
  arrange(desc(eventdate)) %>%
  head(1000)   # just pull first 1000

df <- collect(tbl)  # bring into R



