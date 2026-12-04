library(readxl)
library(tidyverse)
d<-read_excel("GSAF5.xls")
d <-d %>% filter(Country %in% c("USA"))
#Need to clean up state, remove BAHAMAS, Bahamas, Johnston Atoll, Guam, Cayman Islands, Maui, North & South Carolina, Palmyra Atoll, Puerto Rico, Samoa, US Virgin Islands, Virgin Islands, Wake Island, NA
#remove Carolina coast to Carolina
#Change Franklin County, Florida to Florida
#Change Galveston to Texas
#Change Long Island NY to New York
#CHange Los Angles to California 
#CHange Off California to California
#change Floria to Florida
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

z<- d %>%
  group_by(State) %>%
  summarise(Bites = n(), .groups = "drop") #Florida, Hawaii, California are the main hotspots




# Lets focus on just the atlantic states for now----
atlantic_states <- c(
  "Florida",
  "Georgia",
  "South Carolina",
  "North Carolina",
  "Virginia",
  "Maryland",
  "Delaware",
  "New Jersey",
  "New York",
  "Connecticut",
  "Rhode Island",
  "Massachusetts",
  "New Hampshire",
  "Maine"
)

d <- d %>%
  filter(State %in% atlantic_states)
unique(d$State)
d <- d %>%
  group_by(Year) %>%
  summarise(Bites = n(), .groups = "drop")
d <-d %>% filter(Year>1949)
d <-d %>% filter(Year<2026)
# have to add zeros for when no data is present 
d$Year<-as.numeric(d$Year)
d$Bites-as.numeric(d$Bites)
d <- d %>%
  mutate(Year = as.numeric(as.character(Year))) %>%
  filter(!is.na(Year), Year != 0) %>%
  group_by(Year) %>%
  summarise(Bites = sum(Bites, na.rm = TRUE), .groups = "drop") %>%
  complete(
    Year = seq(min(Year), max(Year), by = 1),
    fill = list(Bites = 0)
  )
length(unique(d$Year))
P1<-ggplot(d, aes(as.numeric(Year),Bites)) +
  geom_point()+
  geom_smooth(method="lm", se=F)+
  stat_summary(fun.data = mean_se,geom = "errorbar", color="black") +
  labs(x="Year", y= "Attacks/Year (USA)")+
  guides(fill = "none")+
  guides(color = "none")+
  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) + theme(legend.position = "none")
a<-lm(as.numeric(d$Year)~d$Bites)
summary(a)



d<-read_excel("GSAF5.xls")
d <-d %>% filter(Country %in% c("USA"))
d <- d %>%
  group_by(Year, State) %>%
  summarise(Bites = n(), .groups = "drop")
d <-d %>% filter(Year>1949)
d <-d %>% filter(Year<2026)

#Need to clean up state, remove BAHAMAS, Bahamas, Johnston Atoll, Guam, Cayman Islands, Maui, North & South Carolina, Palmyra Atoll, Puerto Rico, Samoa, US Virgin Islands, Virgin Islands, Wake Island, NA
#remove Carolina coast to Carolina
#Change Franklin County, Florida to Florida
#Change Galveston to Texas
#Change Long Island NY to New York
#CHange Los Angles to California 
#CHange Off California to California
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
# Lets focus on just the atlantic states for now----
atlantic_states <- c(
  "Florida",
  "Georgia",
  "South Carolina",
  "North Carolina",
  "Virginia",
  "Maryland",
  "Delaware",
  "New Jersey",
  "New York",
  "Connecticut",
  "Rhode Island",
  "Massachusetts",
  "New Hampshire",
  "Maine"
)

d <- d %>%
  filter(State %in% atlantic_states)
unique(d$State)
# have to add zeros for when no data is present 
d$Year<-as.numeric(d$Year)
d$Bites-as.numeric(d$Bites)
d <- d %>%
  mutate(Year = as.numeric(as.character(Year))) %>%
  filter(!is.na(Year), Year != 0) %>%
  group_by(State, Year) %>%
  summarise(Bites = sum(Bites, na.rm = TRUE), .groups = "drop") %>%
  complete(
    State,
    Year = seq(min(Year), max(Year), by = 1),
    fill = list(Bites = 0)
  )
ggplot(d, aes(as.numeric(Year),Bites, color=State)) +
  geom_point()+
  geom_smooth(method="lm", se=F)+
  labs(x="Year", y= "Attacks/Year (USA)")+

  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) + theme(legend.position = "right")+ facet_wrap(~State,scales = "free_y")
# the only state with enough meaningful data is Florida so lets look into where it is occuring need to determin the locations and coordiates for those locations 

d<-read_excel("GSAF5.xls")
d <-d %>% filter(Country %in% c("USA"))

d <-d %>% filter(Year>1949)
d <-d %>% filter(Year<2026)

#Need to clean up state, remove BAHAMAS, Bahamas, Johnston Atoll, Guam, Cayman Islands, Maui, North & South Carolina, Palmyra Atoll, Puerto Rico, Samoa, US Virgin Islands, Virgin Islands, Wake Island, NA
#remove Carolina coast to Carolina
#Change Franklin County, Florida to Florida
#Change Galveston to Texas
#Change Long Island NY to New York
#CHange Los Angles to California 
#CHange Off California to California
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
# Lets focus on just the atlantic states for now----


d <- d %>%
  filter(State %in% "Florida")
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
writexl::write_xlsx(x, "data_missing_coords.xlsx")






















coords_NA <-coords %>% filter(Latitude%in% c("NA", NA))
library(dplyr)
library(stringr)
library(tidygeocoder)
#this is straight from chat so neeed to make sure its any good
coords_NA <- coords_NA %>%
  mutate(
    Location_original = Location,
    Location_clean = Location %>%
      str_replace_all("\u00a0", " ") %>%
      str_squish() %>%
      str_remove_all('^"|"$')
  ) %>%
  mutate(
    Location_clean = str_replace_all(
      Location_clean,
      c(
        "Fort Zachrry Tatlor" = "Fort Zachary Taylor",
        "Higkand Beach" = "Highland Beach",
        "Walton Beach Psrk" = "Walton Rocks Beach Park",
        "Block Houe Beach" = "Blockhouse Beach",
        "Lighhouse Point Park" = "Lighthouse Point Park",
        "Jacksonvlle" = "Jacksonville",
        "Hugenot Beach" = "Huguenot Beach",
        "St. John's County" = "St. Johns County",
        "St. John's" = "St. Johns",
        "St Lucie Couny" = "St Lucie County",
        "St Lucie County" = "St. Lucie County",
        "Volusia Countyy" = "Volusia County",
        "Boyton Beach" = "Boynton Beach",
        "Taverniier" = "Tavernier",
        "Atlantiic Beach" = "Atlantic Beach",
        "Pinnellas County" = "Pinellas County",
        "Duval Country" = "Duval County",
        "Behune Beach" = "Bethune Beach",
        "Artifical reef" = "Artificial reef",
        "½ mile" = "half mile",
        "Apachicola" = "Apalachicola"
      )
    )
  )
coords2 <- coords_NA %>%
  geocode(
    address =Location_clean,
    method = "osm",
    lat = Latitude,
    long = Longitude
  )

# we are going to want to group these by general area so we have some replication so we can use latitude ranges of 5 degrees
x$Latitude_Rounded<-round(x$Latitude)
d <- x %>%
  group_by(Year, Latitude_Rounded) %>%
  summarise(Bites = n(), .groups = "drop")



library(RgoogleMaps)  
library(ggmap)
register_stadiamaps("7553dafa-48e9-487d-967a-24bd2688b865", write = FALSE)
base = get_map(location=c(-90,24,-73,35),zoom=8, maptype="stamen_terrain") # Get base map
map1 = ggmap(base)


#Map with circles behind points

map2 <- map1 +  
  
  geom_point(data = x, aes(y = Latitude, x = Longitude, fill = as.factor(Year)), color="black",alpha=0.5, size=2, shape=21, show.legend = TRUE)+
  labs(y = "Latitude (°)", x = "Longitude (°)") +
  theme_bw()  +
  guides(color = guide_legend(title = "Location", ncol = 1))+
  labs(y="Latitude (\u00B0)", x="Longitude (\u00B0)") +
  theme_bw() + theme(legend.position="right", axis.text = element_text(size = rel(0.75)), legend.key = element_rect(colour = "white"), axis.text.x = element_text(angle=45, vjust=0.5))+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(face = "bold"))+
  guides(colour = guide_legend(title = "Location",ncol = 1))+
  theme(legend.title = element_text(size=7))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))
map2

d <- d %>%
  mutate(Year = as.numeric(as.character(Year))) %>%
  filter(!is.na(Year), Year != 0) %>%
  group_by(Latitude_Rounded, Year) %>%
  summarise(Bites = sum(Bites, na.rm = TRUE), .groups = "drop") %>%
  complete(
    Latitude_Rounded,
    Year = seq(min(Year), max(Year), by = 1),
    fill = list(Bites = 0)
  )
d <- x %>%
  group_by(Year) %>%
  summarise(Latitude = mean(Latitude))
d <-d %>% filter(Latitude >0)

ggplot(z, aes(Year,Latitude) )+
  geom_point(stat = "summary")+
  stat_summary(fun.data = mean_se,geom = "errorbar", color="black") +
  geom_line(aes(y = predicted), color = "red", linewidth = 1) +
  labs(x="Year", y= "Average Attack Latitude (Florida)")+

  
  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) 
a<-lm(d$Year~d$Latitude)
summary(a)

library(glmmTMB)
x$Location<-"Flordia"
z<-x %>% filter(Latitude>0)
z$Latitude_Rounded <- round(z$Latitude)
hist(z$Latitude)
model_nb <- glmmTMB(
  Latitude_Rounded  ~ Year ,
  data = z,
  family = nbinom2(link = "log")
)
model_nb<- glmmTMB(
  Latitude ~ Year,
  data = z,
  family = gaussian(link = "identity")
)
model_nb<- glmmTMB(
  Latitude ~ Year,
  data = z,
  family = Gamma(link = "log")
)
model_nb<- glmmTMB(
  Latitude ~ Year,
  data = z,
  family = t_family(link = "identity")
)
r.squaredGLMM(model_nb_jacks)
summary(model_nb)
library(DHARMa )
sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plotResiduals(sim_beta, form = z$Year)
family_params(model_nb)
model_nb$sdr$pdHess
# Diagnostic plots
plot(sim_beta)

z$predicted <- predict(model_nb, type = "response")
