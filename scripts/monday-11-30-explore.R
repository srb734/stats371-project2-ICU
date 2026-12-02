#stats 371 final proj 2

library(tidyverse)
library(Stat2Data)
library(ggplot2)

data("ICU")

my.ICU <- ICU %>%
  mutate(Survive = as.factor(ifelse(Survive == 1, 'Discharged', 'Died'))) %>%
  mutate(Sex = as.factor(ifelse(Sex == 1, 'Female', 'Male'))) %>%
  mutate(Infection = as.factor(ifelse(Infection == 1, 'Infection suspected', 'No infection'))) %>%
  mutate(Emergency = as.factor(ifelse(Emergency == 1, 'Emergency admission', 'Elective admission'))) %>%
  mutate(AgeGroup = as.factor(ifelse(AgeGroup == 1, "Young", ifelse(AgeGroup == 2, "Middle", ifelse(AgeGroup == 3, "Old", "dne")))))


#interaction of syst bp x mortality , facet by infection or survival
#sys bp of <65 indicates shock 

ggplot(my.ICU, aes(x = SysBP, y= Survive))+
  facet_wrap(~Infection)+
  geom_boxplot() +
  labs(title = "ICU Systolic Blood Pressure vs Survival", subtitle = "Facet by Infection")

ggplot(my.ICU, aes(x = SysBP, y= Infection))+
  facet_wrap(~Survive)+
  geom_boxplot() +
  labs(title = "ICU Systolic Blood Pressure vs Infection", subtitle = "Facet by Survival")



ggplot(my.ICU, aes(x = SysBP, y= Infection, color = Survive))+
  #facet_wrap(~)+
  geom_jitter() +
  labs(title = "ICU Systolic Blood Pressure vs Infection", subtitle = "Colored by Infection")


##Infection mortality

ggplot(my.ICU, aes(x = Infection, y = Survive))+
  geom_jitter()


ICU.infected <- filter(my.ICU, Infection == 'Infection suspected')

infect.metadata <- ICU.infected %>%
  group_by(Survive) %>%
  count()

ICU.not.infected <- filter(my.ICU, Infection == 'No infection')
not.infect.metadata <- ICU.not.infected %>%
  group_by(Survive) %>%
  count()


ICU.metadata <- rbind(infect.metadata, not.infect.metadata)
                           


#######DEC2

hypertensive <- my.ICU %>%
  filter(SysBP > 130 ) %>%
  mutate(BPCat = "hypertensive")

normal <- my.ICU %>%
  filter(90 < SysBP & SysBP < 129) %>%
  mutate(BPCat = "normal")


hypotensive <- my.ICU %>%
  filter(SysBP < 90) %>%
  mutate(BPCat = "hypotensive")

ICU.BPs <- rbind(hypertensive, normal, hypotensive)


