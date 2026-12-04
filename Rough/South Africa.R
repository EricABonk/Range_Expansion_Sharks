#South Africa 
library(readxl)
library(tidyverse)
x<-read_excel("South_Africa.xlsx")
x <- x%>%
  
  mutate(Country = recode(Country, 
                          "AUSTRALIA" = "Australia", "SOUTH AFRICA" ="South Africa" )
  )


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
x$Location<-"South Africa"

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
  Latitude ~ Year,
  data = x,
  family = Gamma(link = "log")
)
sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)
plot(sim_beta)



unique(x$Country)


x$Year<-as.numeric(x$Year)

x <-x%>% filter(!Year<1963)
x <-x%>% filter(!Year>2023)
x <- x %>%
  mutate(Year_sc = as.numeric(scale(Year)))

model_nb<- glmmTMB(
  Latitude ~ as.numeric(Year),
  data = x,
  family = t_family(link = "identity"), 
  )#Good model

summary(model_nb)



model_nb_bfgs <- update(
  model_nb,
  control = glmmTMBControl(
    optimizer = optim,
    optArgs = list(method = "BFGS")
  )
)
summary(model_nb_bfgs)
# COnvert back 
fixef(model_nb_bfgs)$cond[2] / sd(x$Year, na.rm = TRUE) #-0.0186645 
fixef(model_nb)
fixef(model_nb_bfgs)

logLik(model_nb)
logLik(model_nb_bfgs)
summary(model_nb_bfgs)
model_nb_bfgs$fit$convergence
model_nb_bfgs$sdr$pdHess
model_nb_bfgs$fit$message
summary(model_nb2)

glmmTMB::diagnose(model_nb)
model_nb$fit$message
model_nb$sdr$pdHess

sim_beta <- simulateResiduals(
  fittedModel = model_nb_bfgs,
  n = 1000
)
model_nb2$fit$convergence
model_nb2$sdr$pdHess
model_nb2$fit$message
plot(sim_beta)

summary(model_nb)
library(DHARMa )

# Diagnostic plots
plot(sim_beta)

x$predicted <- predict(model_nb_bfgs, type = "response")
South_Africa <- ggplot(x, aes(Year, Latitude)) +
  geom_point(stat = "summary") +
  stat_summary(fun.data = mean_se, geom = "errorbar", color = "black") +
  geom_line(aes(y = predicted), color = "red", linewidth = 1) +
  labs(
    x = "Year",
    y = "Average Attack Latitude (South Africa)"
  ) +
  theme_classic() +
  theme(
    legend.text = element_text(size = 8, face = "bold"),
    legend.key.size = unit(.2, "cm"),
    legend.title = element_text(size = 8, face = "bold"),
    axis.text.x = element_text(size = 8, face = "bold"),
    axis.title = element_text(size = 8, face = "bold"),
    axis.text.y = element_text(size = 8, face = "bold")
  )
