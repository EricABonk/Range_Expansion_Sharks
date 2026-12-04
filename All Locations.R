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




x<-data
x <-x%>% filter(!Latitude%in% c("NA", NA))

unique(x$Country)
x$Year<-as.numeric(x$Year)


x <-x%>% filter(!Year<1963)
x <-x%>% filter(!Year>2023)
x <- x %>%
  mutate(Year_sc = as.numeric(scale(Year)))
model_nb<- glmmTMB(
  Latitude ~Year +(1| Location),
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
plotResiduals(sim_beta, form = x$Year)
family_params(model_nb)
model_nb$sdr$pdHess
# Diagnostic plots
plot(sim_beta)

x$predicted <- predict(model_nb, type = "response")

pred <- expand.grid(
  Year = seq(
    min(x$Year, na.rm = TRUE),
    max(x$Year, na.rm = TRUE),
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

Plot1<-ggplot(x, aes(Year,Latitude, color=Location) )+
  geom_point(stat = "summary")+
  stat_summary(fun.data = mean_se,geom = "errorbar") +
  geom_line(aes(y = predicted), linewidth = 1) +
  labs(x="Year", y= "Average Attack Latitude From Equator")+
  
  geom_line(
    data = pred,
    aes(
      x = Year,
      y = pred_model1,
    ),    linewidth = 1.5,
    color = "black",show.legend = FALSE
  ) +
  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) 



ggplot(x, aes(Year,Latitude) )+
  geom_point(stat = "summary")+
  stat_summary(fun.data = mean_se,geom = "errorbar") +

  labs(x="Year", y= "Average Attack Latitude From Equator")+
  
  geom_line(
    data = pred,
    aes(
      x = Year,
      y = pred_model1,
    ),    linewidth = 1.5,
    color = "black",show.legend = FALSE
  ) +
  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) 




# Ensure Year is numeric
x$Year <- as.numeric(as.character(x$Year))
pred$Year <- as.numeric(as.character(pred$Year))

# Plot
ggplot(x, aes(x = Year, y = Latitude)) +
  
  geom_boxplot(
    aes(group = Year),
    fill = "white",
    colour = "grey30",  outlier.shape = NA
  ) +
  coord_cartesian(ylim = c(10,50)) +
  geom_line(
    data = pred,
    aes(x = Year, y = pred_model1, group = 1),
    inherit.aes = FALSE,
    linewidth = 1.2,
    colour = "black"
  ) +
  
  labs(
    x = "Year",
    y = "Average Attack Latitude From Equator"
  ) +
  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) +
  scale_x_continuous(
    breaks = scales::pretty_breaks(n = 10)
  )


# Each country seperately----

USA <-x%>% filter(Country%in% c("USA"))
unique(x$Country)
model_nb<- glmmTMB(
  Latitude ~ Year,
  data = USA,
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

library(DHARMa )
sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plot(sim_beta)
plotResiduals(sim_beta, form = USA$Year)
family_params(model_nb)
model_nb$sdr$pdHess
# Diagnostic plots
plot(sim_beta)

USA$predicted <- predict(model_nb, type = "response")

USA_plot<-ggplot(USA, aes(Year,Latitude) )+
  geom_point(stat = "summary")+
  stat_summary(fun.data = mean_se,geom = "errorbar", color="black") +
  geom_line(aes(y = predicted), color = "red", linewidth = 1) +
  labs(x="Year", y= "Average Attack Latitude (USA)")+
  coord_cartesian(ylim = c(20,40)) +
  
  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) 






x <-x%>% filter(!Year<1963)
x <-x%>% filter(!Year>2023)

SA <-x%>% filter(Country%in% c("South Africa"))
unique(x$Country)
SA$Latitude<--1*SA$Latitude
model_nb<- glmmTMB(
  Latitude ~ Year,
  data = SA,
  family = t_family(link = "identity")
)


summary(model_nb)

glmmTMB::diagnose(model_nb)

sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plot(sim_beta)
r.squaredGLMM(model_nb)
summary(model_nb)

library(DHARMa )
sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plot(sim_beta)
plotResiduals(sim_beta, form = SA$Year)
family_params(model_nb)
model_nb$sdr$pdHess
# Diagnostic plots
plot(sim_beta)

SA$predicted <- predict(model_nb, type = "response")

SA_plot<-ggplot(SA, aes(Year,Latitude) )+
  geom_point(stat = "summary")+
  stat_summary(fun.data = mean_se,geom = "errorbar", color="black") +
  geom_line(aes(y = predicted), color = "red", linewidth = 1) +
  labs(x="Year", y= "Average Attack Latitude (South Africa)")+
  coord_cartesian(ylim = c(-25,-40)) +
  
  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) 









AU <-x%>% filter(Country%in% c("Australia"))
unique(x$Country)
AU$Latitude<--1*AU$Latitude
model_nb<- glmmTMB(
  Latitude ~ Year,
  data = AU ,
  family = t_family(link = "identity")
)


summary(model_nb)




Australia<-ggplot(AU, aes(Year,Latitude) )+
  geom_point(stat = "summary")+
  stat_summary(fun.data = mean_se,geom = "errorbar", color="black") +
  
  labs(x="Year", y= "Average Attack Latitude (Australia)")+
  

  coord_cartesian(ylim = c(0,-60)) +
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) 
Australia



P<-ggarrange(USA_plot, SA_plot, Australia, labels = c("B", "C", "D"), nrow=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
ggarrange(Plot1, P, labels = c("A"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))

ggarrange(Plot1, P, ncol=1)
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


