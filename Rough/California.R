#California----
library(readxl)
library(tidyverse)
x<-read_excel("California.xlsx")
y<-read_excel("Florida.xlsx")
x<-vctrs::vec_c(x,y)
x <-x%>% filter(!Latitude%in% c("NA", NA))


unique(x$Latitude)
library(dplyr)
library(stringr)
library(tidygeocoder)

d <- x %>%
  group_by(Year) %>%
  summarise(Latitude = mean(Latitude))
d <- x %>%
  group_by(Year) %>%
     summarise(Bites = n(), .groups = "drop")
x$Latitude<-as.numeric(x$Latitude)

a<-lm(x$Year~x$Latitude)
summary(a)

library(glmmTMB)
library(DHARMa)
x$Location<-"USA (California & Florida)"
#x$Location<-"California"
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
summary(model_nb)
model_nb<- glmmTMB(
  Latitude ~ Year,
  data = x,
  family = t_family(link = "identity")
)#Good model

glmmTMB::diagnose(model_nb)
summary(model_nb)
sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plot(sim_beta)
r.squaredGLMM(model_nb_jacks)
summary(model_nb)
mean(x$Latitude)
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
California<-ggplot(x, aes(Year,Latitude) )+
  geom_point()+
  stat_summary(fun.data = mean_se,geom = "errorbar", color="black") +
  geom_line(aes(y = predicted), color = "red", linewidth = 1) +
  labs(x="Year", y= "Average Attack Latitude (California)")+
  

  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) 
