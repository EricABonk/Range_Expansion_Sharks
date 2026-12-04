#Australia
library(readxl)
library(tidyverse)
x<-read_excel("Australia.xlsx")


x <-x%>% filter(!Latitude%in% c("NA", NA))
mean(x$Latitude)
unique(x$Latitude)
library(dplyr)
library(stringr)
library(tidygeocoder)

d <- x %>%
  group_by(Year) %>%
  summarise(Latitude = mean(Latitude))

x$Latitude<-as.numeric(x$Latitude)

a<-lm(x$Year~x$Latitude)
summary(a)

library(glmmTMB)
library(DHARMa)
x$Location<-"Australia"
x$Year<-as.numeric(x$Year)
x$Latitude_Rounded <- round(x$Latitude)

x$Year<-as.numeric(x$Year)
hist(x$Latitude)
model_nb <- glmmTMB(
  Latitude_Rounded  ~ Year ,
  data = x,
  family = nbinom2(link = "log")
)
sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plot(sim_beta)
model_nb<- glmmTMB(
  Latitude ~ Year,
  data = x,
  family = gaussian(link = "identity")
)
sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plot(sim_beta)
model_nb<- glmmTMB(
  -Latitude ~ Year,
  data = x,
  family = Gamma(link = "log")
)
sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plot(sim_beta)
summary(model_nb)
x$Year<-as.numeric(x$Year)

x <-x%>% filter(!Year<1963)
x <-x%>% filter(!Year>2023)

model_nb<- glmmTMB(
  Latitude ~ as.numeric(Year),
  data = x,
  family = t_family(link = "identity")
)#Good model
summary(model_nb)
sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plot(sim_beta)

summary(model_nb)
library(DHARMa )
sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plot(sim_beta)
plotResiduals(sim_beta, form = x$Year)
family_params(model_nb)
model_nb$sdr$pdHess
# Diagnostic plots
plot(sim_beta)

x$predicted <- predict(model_nb, type = "response")
Australia<-ggplot(x, aes(Year,Latitude) )+
  geom_point(stat = "summary")+
  stat_summary(fun.data = mean_se,geom = "errorbar", color="black") +
 
  labs(x="Year", y= "Average Attack Latitude (Australia)")+
  
  
  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) 
Australia

library(ggpubr)
ggarrange(Florida,South_Africa,Australia)



library(RgoogleMaps)  
library(ggmap)


register_stadiamaps("7553dafa-48e9-487d-967a-24bd2688b865", write = FALSE)
base = get_map(location=c(100,-50,160,0),zoom=5, maptype="stamen_terrain") # Get base map
map1 = ggmap(base)
map1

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

d <- x %>%
  group_by(State) %>%
  summarise(Bites = n(), .groups = "drop")

