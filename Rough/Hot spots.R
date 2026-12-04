#Hotspots---
d<-read_excel("GSAF5.xls")
d <-d %>% filter(Year>1949)
d <-d %>% filter(Year<2026)
d <- d %>%
  group_by(Country) %>%
  summarise(Bites = n(), .groups = "drop") #USA, AUSTRALIA, SOUTH AFRICA
d<-read_excel("GSAF5.xls")
d <-d %>% filter(Year>1949)
d <-d %>% filter(Year<2026)
d <-d %>% filter(Country %in% c("AUSTRALIA"))
d <- d %>%
  group_by(State) %>%
  summarise(Bites = n(), .groups = "drop") #New South Wales, Queensland, Western Australia, South Australia (southern latitude change possible with this one)



d<-read_excel("GSAF5.xls")
d <-d %>% filter(Year>1949)
d <-d %>% filter(Year<2026)
d <-d %>% filter(Country %in% c("SOUTH AFRICA"))
d <- d %>%
  group_by(State) %>%
  summarise(Bites = n(), .groups = "drop") #KwaZulu-Natal, Western Cape Province, Eastern Cape Province
