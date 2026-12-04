#USA

library(readxl)
library(tidyverse)
x<-read_excel("California.xlsx")
y<-read_excel("Florida.xlsx")
z<-read_excel("USA.xlsx")
unique(z$State)
z$Year<-as.numeric(z$Year)
x<-vctrs::vec_c(x,y)
x<-vctrs::vec_c(x,z)
x <-x%>% filter(!Latitude%in% c("NA", NA))

d <- x %>%
  group_by(Year) %>%
  summarise(Bites = n(), .groups = "drop")


#Good model
x$Year<-as.numeric(x$Year)
x <-x%>% filter(!Year<1963)
x <-x%>% filter(!Year>2023)
z<-(unique(x$Year))
range(z)
model_nb<- glmmTMB(
  Latitude ~ Year,
  data = x,
  family = t_family(link = "identity")
)

summary(model_nb)

glmmTMB::diagnose(model_nb)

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

USA<-ggplot(x, aes(Year,Latitude) )+
  geom_point(stat = "summary")+
  stat_summary(fun.data = mean_se,geom = "errorbar", color="black") +
  geom_line(aes(y = predicted), color = "red", linewidth = 1) +
  labs(x="Year", y= "Average Attack Latitude (USA)")+
  

  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) 
