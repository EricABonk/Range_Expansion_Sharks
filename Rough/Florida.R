library(readxl)
library(tidyverse)
x<-read_excel("Florida.xlsx")

mean(x$Latitude)
x <-x%>% filter(!Latitude%in% c("NA", NA))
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
x$Location<-"Flordia"

x$Latitude_Rounded <- round(x$Latitude)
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
  Latitude ~ Year,
  data = x,
  family = Gamma(link = "log")
)
sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plot(sim_beta)

model_nb<- glmmTMB(
  Latitude ~ Year,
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
Florida<-ggplot(x, aes(Year,Latitude) )+
  geom_point(stat = "summary")+
  stat_summary(fun.data = mean_se,geom = "errorbar", color="black") +
  geom_line(aes(y = predicted), color = "red", linewidth = 1) +
  labs(x="Year", y= "Average Attack Latitude (Florida)")+

  coord_cartesian(ylim = c(21, 33))+
  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) 
  