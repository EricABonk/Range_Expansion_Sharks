#Coordinates missing california 


d<-read_excel("GSAF5.xls")
d <-d %>% filter(Country %in% c("USA"))

d <-d %>% filter(Year>1949)
d <-d %>% filter(Year<2026)

#Need to clean up state, remove BAHAMAS, Bahamas, Johnston Atoll, Guam, Cayman Islands, Maui, North & South Carolina, Palmyra Atoll, Puerto Rico, Samoa, US Virgin Islands, Virgin Islands, Wake Island, NA
#remove Carolina coast to Carolina
#Change Franklin County, Florida to Florida
#Change Galveston to Texas
#Change Long Island NY to New York
#Change Los Angles to California 
#Change Off California to California
library(dplyr)

d <- d %>%
  filter(
    !is.na(State),
    !State %in% c(
      "BAHAMAS", "Bahamas", "Johnston Atoll", "Guam",
      "Cayman Islands", "Maui", "North Carolina", "South Carolina",
      "Palmyra Atoll", "Puerto Rico", "Samoa", "US Virgin Islands",
      "Virgin Islands", "Wake Island"
    )
  ) %>%
  mutate(
    State = case_when(
      State == "Carolina coast" ~ "Carolina",
      State == "Franklin County, Florida" ~ "Florida",
      State == "Galveston" ~ "Texas",
      State == "Long Island NY" ~ "New York",
      State == "Los Angles" ~ "California",
      State == "Off California" ~ "California",
      State == "Floria" ~ "Florida",
      TRUE ~ State
    )
  )



d <- d %>%
  filter(State %in% "California")
unique(d$State)
# have to add zeros for when no data is present 
d$Year<-as.numeric(d$Year)
d$Bites-as.numeric(d$Bites)
unique(d$Location)

#over 500 locations so we aint doing that by hand. We will need to check the coords are legit I have not used this package before. 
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
writexl::write_xlsx(x, "California_data_missing_coords.xlsx")
