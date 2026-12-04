
d<-read_excel("GSAF5.xls")
x <-x%>% filter(!Year<1963)
x <-x%>% filter(!Year>2023)
d <- d %>%
  group_by(Country) %>%
  summarise(Bites = n(), .groups = "drop")
library(dplyr)
library(stringr)
library(countrycode)
library(sf)
library(rnaturalearth)
library(tidyverse)
dat_clean <- d %>%
  mutate(
    Country = str_squish(str_to_upper(Country)),
    ISO3 = countrycode(
      Country,
      origin = "country.name",
      destination = "iso3c",
      warn = FALSE
    )
  ) %>%  filter(!is.na(ISO3))

unique(dat_clean$ISO3)
countries <- ne_countries(
  scale = "medium",
  returnclass = "sf"
)


country_coords <- countries %>%
  st_transform(6933) %>%
  mutate(geometry = st_point_on_surface(geometry)) %>%
  st_transform(4326) %>%
  mutate(
    Longitude = st_coordinates(geometry)[, 1],
    Latitude = st_coordinates(geometry)[, 2],
    ISO3 = ifelse(iso_a3 == "-99", adm0_a3, iso_a3)
  ) %>%
  st_drop_geometry() %>%
  dplyr::select(ISO3, Longitude, Latitude) %>%
  filter(ISO3 != "-99") %>%
  distinct(ISO3, .keep_all = TRUE)

unique(country_coords$ISO3)
dat_clean2<-left_join(dat_clean, country_coords)
territory_coords <- tibble(
  Country = c("MARTINIQUE", "MAYOTTE", "REUNION", "REUNION ISLAND"),
  Longitude = c(-61.0242, 45.1662, 55.5364, 55.5364),
  Latitude = c(14.6415, -12.8275, -21.1151, -21.1151)
)



dat_clean3 <- dat_clean2 %>%
  left_join(territory_coords, by = "Country", suffix = c("", "_new")) %>%
  mutate(
    Longitude = coalesce(Longitude, Longitude_new),
    Latitude = coalesce(Latitude, Latitude_new)
  ) %>%
  dplyr::select(-Longitude_new, -Latitude_new)

dat_clean4 <-dat_clean3%>% filter(Latitude %in% c(NA))

dat <- dat_clean3%>%
  group_by(ISO3, Latitude, Longitude) %>%
  summarise(Bites=sum(Bites),
            .groups = "drop")
length(unique(dat$ISO3))
library(RgoogleMaps)  
library(ggmap)

register_stadiamaps("7553dafa-48e9-487d-967a-24bd2688b865", write = FALSE)
base = get_map(location=c(-170,-60,170,75),zoom=4, maptype="stamen_terrain") # Get base map
map1 = ggmap(base)
map1


Map3<-map1 +  
  geom_point(
    data = dat,
    aes(y = Latitude, x = Longitude,
        fill = as.numeric(Bites),
        size = as.numeric(Bites)*5), alpha=.75,shape=21, color="black",
    show.legend = c(size = FALSE, color = TRUE)
  ) +
  labs(y = "Latitude (°)", x = "Longitude (°)") +
  theme_bw() +

  scale_fill_gradientn(
    colours = c("green", "yellow", "orange", "red"),
    name = "Number of Shark \nAttacks (1963-2023)")+
  guides(color = guide_colorbar(title = "Number of Shark \nAttacks (1963-2023)"))+
  labs(y="Latitude (\u00B0)", x="Longitude (\u00B0)") +
  theme_bw() + theme(legend.position="right", axis.text = element_text(size = rel(0.25)), legend.key = element_rect(colour = "white"), axis.text.x = element_text(angle=45, vjust=0.5))+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(face = "bold"))+
  
  theme(legend.title = element_text(size=7))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))



x<-read_excel("GSAF5.xls")
x$Year <- as.numeric(as.character(x$Year))
x <-x%>% filter(!Year<1963)
x <-x%>% filter(!Year>2023)
range(x$Year)

d <- x %>%
  group_by(Year) %>%
  summarise(Bites = n(), .groups = "drop")


d$Year <- as.numeric(as.character(d$Year))

P1<-ggplot(d, aes(x = Year, y = Bites)) +
  geom_point(stat = "summary") +
  stat_summary(fun.data = mean_se, geom = "errorbar", color = "black") +
  labs(x = "Year", y = "Number of Shark Attacks") +
  geom_line(
    
  )+
  theme_classic() +
  theme(
    legend.text = element_text(size = 8, face = "bold"),
    legend.key.size = unit(.2, "cm"),
    legend.title = element_text(size = 8, face = "bold"),
    axis.text.x = element_text(size = 8, face = "bold"),
    axis.text.y = element_text(size = 8, face = "bold"),
    axis.title = element_text(size = 8, face = "bold")
  )
ggarrange(Map3,labels = c("A"), nrow=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
ggarrange(P1,labels = c("B"), nrow=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
