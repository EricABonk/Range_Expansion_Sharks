#Coordinates missing Australia 


d<-read_excel("GSAF5.xls")
unique(d$Country)
d <-d %>% filter(Country %in% c("South Africa","SOUTH AFRICA"))

d <-d %>% filter(Year>1949)
d <-d %>% filter(Year<2026)

library(dplyr)
install.packages("tidygeocoder")
library(tidygeocoder)

locations <- d %>%
  distinct(Location) %>%
  filter(!is.na(Location))
#This function will take a bit to run 
coords <- locations %>%
  geocode(
    address = Location,
    method = "osm",
    lat = Latitude,
    long = Longitude
  )

# Theres a lot of NA values so we have to clean up the locations really the only way to do that is by hand sadly. 
x<-left_join(d, coords)
writexl::write_xlsx(x, "South_Africa_data_missing_coords.xlsx")
