#Temperature 
install.packages("devtools")
library(devtools)
install_github(repo = "michaelmalick/r-ersst", force=TRUE)
library(ersst)
library(raster)

# add sst data to fish data #
sst_download(
  years = 1963:2023,
  months = 1:12,
  save.dir = "./data/sst/",
  version = 5
)
# this loads the above data into R 
sst <- sst_load(1963:2023, 1:12, "./data/sst/", version = 5) 

# turns the data into a data frame
sst_df <- sst_dataframe(sst) %>%
  relocate(lat, .before = lon)

# calculate mean sst for each lat lon combo for march through aug
sst_summed <-
  sst_df %>%
  mutate(lat_lon = factor(paste(lat, lon))) %>%
  group_by(year, lat_lon) %>%
  summarise(mean_sst = mean(sst, na.rm = T),
            sd_sst = sd(sst, na.rm = T)) %>%
  separate(lat_lon, c("lat", "lon"), sep = " ") %>%
  mutate(lon = as.numeric(lon),
         lat = as.numeric(lat),
         year = as.numeric(year)) %>%
  mutate(lon = ((lon + 180) %% 360) - 180) # this rotates the longitudes from 0-360 to -180-180

# we make a new  blank data frame of all possible lon and lats by 1 deg interval using expand.grid
res_df <- expand.grid(
  lon = seq(min(sst_summed$lon), max(sst_summed$lon), 1),
  lat = seq(min(sst_summed$lat), max(sst_summed$lat), 1)
)

# split the summed sst data into a list for the loop for interpolation to 1x1 deg grid
ld <- split(sst_summed, sst_summed$year)
# create an empty data frame for results of loop
new_sst_df <- NULL

# loop# out the plots but if you want to see them pop up as you run it you can remove them
for(i in 1:length(ld)) {
  df <- ld[[i]]
  year <- df$year[1]
  df <- df[,c(3, 2, 4, 5)]
  r <- rasterFromXYZ(df)
  #plot(r, main = year)
  new <- merge(res_df, df, all.x = T)
  res_r <- rasterFromXYZ(new) # convert merged data frame to raster object
  #plot(res_r, main = year) # quick plot - terrible coverage
  rb <- resample(r, res_r, "bilinear") # interpolate original raster using the 1x1 deg raster resolution
  #plot(rb, main = year) # check plot
  res(rb) # check the resolution of new raster - 1x1 - good
  # convert new 1x1 raster to data frame for merging to our fish data
  temp_df <- as.data.frame(rb, xy=TRUE) %>%
    mutate(year = year) %>%
    rename(lon = x, lat = y) %>%
    relocate(year, .before = lon)
  new_sst_df <- rbind(new_sst_df, temp_df)
}




new_sst_df


new_sst_df <- new_sst_df %>%
  group_by(lon, lat) %>%
  mutate(location = cur_group_id()) %>%
  ungroup()



ts_slopes <- data.frame(location = character(), 
                        slopes = numeric(), 
                        intercept = numeric(), 
                        p_value = numeric(), 
                        adj_r_squared = numeric(), 
                        std_error = numeric())

location_id <- unique(new_sst_df$location)

#Loop through each Stock ID
ts_slopes <- data.frame(
  location = character(),
  DF = numeric(),
  slopes = numeric(),
  intercept = numeric(),
  p_value = numeric(),
  adj_r_squared = numeric(),
  std_error = numeric()
)

location_id <- unique(new_sst_df$location)
library(NSM3)
# Loop through each location
# Loop through each location
for(loc in location_id) {
  
  print(loc)
  
  tryCatch({
    
    # Extract time series
    time_series_data <- subset(new_sst_df, location == loc)
    
    # Fit Theil-Sen regression
    model_fit <- mblm(
      mean_sst ~ year,
      repeated = FALSE,
      data = time_series_data
    )
    
    model_summary <- summary(model_fit)
    
    slope <- model_fit$coefficients[2]
    int <- model_fit$coefficients[1]
    p <- model_summary$coefficients["year", 4]
    std_error <- model_summary$coefficients["year", 2]
    df <- model_summary$df[2]
    r2 <- model_summary$adj.r.squared
    
    # Append successful results
    ts_slopes <- rbind(
      ts_slopes,
      data.frame(
        location = loc,
        DF = df,
        slopes = slope,
        intercept = int,
        p_value = p,
        adj_r_squared = r2,
        std_error = std_error,
        error = NA_character_
      )
    )
    
  }, error = function(e) {
    
    # Record failed locations
    ts_slopes <<- rbind(
      ts_slopes,
      data.frame(
        location = loc,
        DF = NA,
        slopes = NA,
        intercept = NA,
        p_value = NA,
        adj_r_squared = NA,
        std_error = NA,
        error = conditionMessage(e)
      )
    )
    
    message("Failed location ", loc, ": ", conditionMessage(e))
  })
}

ts_slopes$t_value <- qt(0.975, df = ts_slopes$DF)

df_ts_slopes <- ts_slopes %>%
  mutate(conf_int = t_value * std_error) %>%
  arrange(location)

df_ts_mean_slopes <- ts_slopes %>%
  mutate(count = n()) %>%
  reframe(stock_code = "Mean Slope",
          DF = NA,
          count = mean(count),
          mean_slope = mean(slopes),
          intercept = NA,
          p_value = NA,
          adj_r_squared = NA,
          std_error = NA,
          t_value = NA,
          conf_int = sd(slopes)) %>%
  dplyr::select(-count) %>%
  rename(slopes = mean_slope)

df_ts_slopes$stock_code <- factor(df_ts_slopes$location, levels = df_ts_slopes$location)

df_all_slopes <- vctrs::vec_c(df_ts_slopes, df_ts_mean_slopes)

new_sst_df2<-subset(new_sst_df, select=c(location, lon, lat))
dat<-left_join(df_all_slopes,new_sst_df2)

write.csv(dat,"Temp.csv")

library(writexl)

dat2 <-dat%>% filter(!slopes%in% c(0.00,0, "NA", NA))
range(dat2$slopes)
library(RgoogleMaps)  
library(ggmap)
register_stadiamaps("7553dafa-48e9-487d-967a-24bd2688b865", write = FALSE)
base = get_map(location=c(-170,-60,170,75),zoom=4, maptype="stamen_terrain") # Get base map
map1 = ggmap(base)
map1

#Map with circles behind points

map2 <- map1 +  
  
  geom_point(data = dat2, aes(y = lat, x = lon, color=as.numeric(slopes)),alpha=0.05, size=.25, show.legend = TRUE)+
  labs(y = "Latitude (°)", x = "Longitude (°)") +
  theme_bw()  +
  scale_color_gradientn(
    colours = c("blue", "yellow", "orange", "red"),
    name = "Slope (°C/year)"
  )+
  guides(color = guide_colorbar(title = "Slope (°C/year) \n(1963-2023)"))+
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
map2

install.packages(c("rnaturalearth", "rnaturalearthdata", "sf"))

library(rnaturalearth)
library(sf)
library(dplyr)
library(ggplot2)
world <- ne_countries(scale = "medium", returnclass = "sf")
countries_highlight <- world %>%
  filter(name %in% c("United States of America", "Australia", "South Africa"))
# Convert polygons to longitude/latitude
countries_highlight <- st_transform(countries_highlight, 4326)

# Convert sf polygons to a dataframe for geom_polygon
country_coords <- st_coordinates(countries_highlight) %>%
  as.data.frame()
country_coords <- st_coordinates(countries_highlight) %>%
  as.data.frame() %>%
  mutate(name = countries_highlight$name[L3])
map2+
  geom_point(
    data = country_coords,
    aes(x = X, y = Y),
    fill = NA,
    color = "black",
    size=0.05, 
    inherit.aes = FALSE
  )
country_coords<-as.data.frame(country_coords)
country_coords$lon<-round(country_coords$X)
country_coords$lat<-round(country_coords$Y)
new_sst_df3<-left_join(country_coords,new_sst_df)

new_sst_df3 <-new_sst_df3%>% filter(!mean_sst%in% c("NA", NA))



map1 +  
  
  geom_point(data = new_sst_df3, aes(y = lat, x = lon),alpha=0.05, size=.25, show.legend = TRUE)+
  labs(y = "Latitude (°)", x = "Longitude (°)") +
  theme_bw()  +
  scale_color_gradientn(
    colours = c("blue", "yellow", "orange", "red"),
    name = "Slope (°C/year)"
  )+
  guides(color = guide_colorbar(title = "Slope (°C/year) (1963-2023)"))+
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

unique(new_sst_df3$mean_sst)


d <- new_sst_df3 %>%
  group_by(year, name) %>%
  summarise(mean_sst = mean(mean_sst, na.rm = TRUE),
            .groups = "drop")






d <- d %>%
  rename(Country = name) %>%
  mutate(Country = recode(Country, 
                          "United States of America" = "USA"))
x<-read_excel("California.xlsx")
x$Location<-"USA"
y<-read_excel("Florida.xlsx")
y$Location<-"USA"
z<-read_excel("Australia.xlsx")
z$Location<-"Australia"
a<-read_excel("South_Africa.xlsx")
a$Location<-"South Africa"
f<-read_excel("USA.xlsx")
f$Location<-"USA"
a$Latitude<--1*a$Latitude
z$Latitude<--1*z$Latitude
z$Year<-as.numeric(z$Year)
a$Year<-as.numeric(a$Year)
x$Year<-as.numeric(x$Year)
y$Year<-as.numeric(y$Year)
f$Year<-as.numeric(f$Year)
data<-vctrs::vec_c(y,a,x,f, z)
data <- data%>%

  mutate(Country = recode(Country, 
                          "AUSTRALIA" = "Australia", "SOUTH AFRICA" ="South Africa" )
         )
d <- d %>%
  select(-lat, -lon)
d$Year<-d$year
data<-left_join(data,d)

unique(data$Country)

x<-data
x <-x%>% filter(!Latitude%in% c("NA", NA))
x <-x%>% filter(Latitude)

d <- x %>%
  group_by(Location) %>%
  summarise(mean_sst = mean(mean_sst, na.rm = TRUE),
            .groups = "drop")



x$Year<-as.numeric(x$Year)


x <-x%>% filter(!Year<1963)
x <-x%>% filter(!Year>2023)
x <- x %>%
  mutate(Year_sc = as.numeric(scale(Year)))
model_nb<- glmmTMB(
  Latitude ~mean_sst +(1| Location),
  data = x,
  family = t_family(link = "identity")
)#Good model
summary(model_nb)







model_nb$sdr$pdHess
sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plot(sim_beta)

summary(model_nb)
coef(model_nb)
library(DHARMa )
sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plot(sim_beta)
plotResiduals(sim_beta, form = x$mean_sst)
family_params(model_nb)
model_nb$sdr$pdHess
# Diagnostic plots
plot(sim_beta)

x$predicted <- predict(model_nb, type = "response")

pred <- expand.grid(
  mean_sst = seq(
    min(x$mean_sst, na.rm = TRUE),
    max(x$mean_sst, na.rm = TRUE),
    length.out = 100
  ),
  location = unique(x$Location)
)

# Model 1: population-level predictions
pred$pred_model1 <- predict(
  model_nb,
  newdata = pred,
  type = "response",
  re.form = NA
)
pred <- pred %>%
  rename(Location = location)
#pred <- pred %>%
  group_by(Location) %>%
  filter(
    mean_sst >= min(x$mean_sst[x$Location == first(Location)], na.rm = TRUE),
    mean_sst <= max(x$mean_sst[x$Location == first(Location)], na.rm = TRUE)
  ) %>%
  ungroup()
unique(x$Location)
unique(pred$Location)
ggplot(x, aes(mean_sst,Latitude, color=Location) )+
  geom_point(stat = "summary")+
  stat_summary(fun.data = mean_se,geom = "errorbar") +
  geom_line(aes(y = predicted, group = Country), linewidth = 1.5, color = "black") +
  geom_line(aes(y = predicted, group = Country), linewidth = .75)+
  labs(x="Mean SST", y= "Average Attack Latitude From Equator")+
  
  theme_classic()+
  geom_line(
    data = pred,
    aes(
      x = mean_sst,
      y = pred_model1,
   group=Location ),    linewidth = 1.5,
    color = "black",show.legend = FALSE
  ) +
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))
facet_wrap(~Location,scales = "free")


x2<- x%>%
  group_by(Year, Location) %>%
  summarise(mean_sst = mean(mean_sst, na.rm = TRUE),
            .groups = "drop")


library(dplyr)
library(NSM3)

ts_slopes <- data.frame()

for (loc in unique(x2$Location)) {
  
  time_series_data <- x2 %>%
    filter(Location == loc)
  
  model_fit <- mblm(
    mean_sst ~ Year,
    repeated = FALSE,
    data = time_series_data
  )
  
  model_summary <- summary(model_fit)
  
  ts_slopes <- rbind(
    ts_slopes,
    data.frame(
      Location = loc,
      Slope = unname(model_fit$coefficients[2]),
      Intercept = unname(model_fit$coefficients[1]),
      p_value = model_summary$coefficients["Year", 4],
      std_error = model_summary$coefficients["Year", 2]
    )
  )
}

ts_slopes


d <- x2 %>%
  group_by(Location) %>%
  summarise(mean_sst2 = mean(mean_sst),
            std=std.error(mean_sst))





ggplot(x2, aes(Year,mean_sst, fill=Location, color=Location) )+
  geom_point(stat = "summary", shape=21,color="black" )+
  stat_summary(fun.data = mean_se,geom = "errorbar") +
  geom_smooth(method="lm", se=F, size=1.5, color="black")+
  geom_smooth(method="lm", se=F, size=1)+
  labs(x="Year", y= "Mean SST")+
  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))



ggplot(x2, aes(Year, mean_sst, fill = Location, color = Location)) +
  geom_point(stat = "summary", shape = 21, color = "black") +
  stat_summary(fun.data = mean_se, geom = "errorbar") +
  geom_abline(
    data = ts_slopes,
    aes(slope = Slope, intercept = Intercept, color = Location),
    linewidth = 1.5,color="black",
    inherit.aes = FALSE, show.legend = FALSE
  ) +
  
  geom_abline(
    data = ts_slopes,
    aes(slope = Slope, intercept = Intercept, color = Location),
    linewidth = 1,
    inherit.aes = FALSE,show.legend = FALSE
  ) +
  
  labs(x = "Year", y = "Mean SST") +
  
  theme_classic() +
  theme(
    legend.text = element_text(size = 8, face = "bold"),
    legend.key.size = unit(.2, "cm"),
    legend.title = element_text(size = 8, face = "bold"),
    axis.text.x = element_text(size = 8, face = "bold"),
    axis.title = element_text(size = 8, face = "bold"),
    axis.text.y = element_text(size = 8, face = "bold")
  )


x4 <- x %>%
  mutate(Latitude = ifelse(Location %in% c("Australia", "South Africa"),
                           Latitude * -1,
                           Latitude))

ggplot(x4, aes(x = Latitude, fill = Location)) +
  geom_histogram(bins = 30, alpha = 0.6) +
  facet_wrap(~Location, scales = "free_y") +
  theme_classic() +
  labs(
    x = "Shark attack latitude",
    y = "Number of recorded attacks"
  )
range(x4$Latitude)
j_modI <- gam(
  Latitude ~mean_sst  +
    s(Year, by = as.factor(Location), bs = "ts"
      ),
  data = x,
  method = "REML",
  family = scat(link = "identity"),
  knots = list(Year = c(1963, 2023))
)
summary(j_modI)
gam.check(j_modI) 
hist(x4$Latitude)
x



#For example, if your coefficient is positive, it means that higher SST is associated with higher shark attack latitudes, after accounting for the temporal patterns in each location.

#Importantly, this is not simply asking whether shark attacks occurred at higher latitudes in warmer years.

#It is asking whether SST explains variation in latitude independently of the location-specific temporal patterns included in the model.
#It tests whether mean SST is associated with the latitude of recorded shark attacks across the three study locations, while allowing each location to have its own potentially nonlinear temporal trajectory.


pred <- expand.grid(
  mean_sst = seq(
    min(x$mean_sst, na.rm = TRUE),
    max(x$mean_sst, na.rm = TRUE),
    length.out = 200
  ),
  Location = unique(x4$Location)
)

# Hold Year constant
pred$Year <- mean(x$Year, na.rm = TRUE)

pred$Latitude <- predict(
  j_modI,
  newdata = pred,
  type = "response"
)
pred <- pred %>%
group_by(Location) %>%
  filter(
    mean_sst >= min(x$mean_sst[x$Location == first(Location)], na.rm = TRUE),
    mean_sst <= max(x$mean_sst[x$Location == first(Location)], na.rm = TRUE)
  ) %>%
  ungroup()

pred_overall <- data.frame(
  mean_sst = seq(
    min(x$mean_sst, na.rm = TRUE),
    max(x$mean_sst, na.rm = TRUE),
    length.out = 200
  )
)

pred_overall$Latitude <- predict(
  j_modI,
  newdata = transform(
    pred_overall,
    Year = mean(x$Year, na.rm = TRUE),
    Location = x$Location[1]
  ),
  type = "terms"
)[, "mean_sst"] +
  coef(j_modI)[1]
GAM<-ggplot(x, aes(x = mean_sst, y = Latitude, fill = Location, color=Location)) +
  geom_point(stat = "summary", shape = 21, color = "black") +
  stat_summary(fun.data = mean_se, geom = "errorbar") +
  geom_line(
    data = pred_overall,
    aes(x = mean_sst, y = Latitude),
    inherit.aes = FALSE,
    colour = "black",
    linewidth = 1.4
  )+
  geom_line(
    data = pred,
    aes(y = Latitude),
    linewidth = 1.5, color="black"
  ) +
  
  geom_line(
    data = pred,
    aes(y = Latitude),
    linewidth = 1
  ) +

  labs(x="Mean SST", y= "Average Attack Latitude From Equator")+
  
  theme_classic()+

  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))
summary(j_modI)
