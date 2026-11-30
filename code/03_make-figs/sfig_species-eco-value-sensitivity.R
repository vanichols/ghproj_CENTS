#--nmds results
#--creatd 1 sept 2025
#--cleaned up 16 april 2026

library(tidyverse)
library(CENTSdata)
library(patchwork)
library(ggh4x)
library(ggrepel)
library(ggpubr)
library(ggpattern)

rm(list = ls())

source("code/00_color-palettes.R")
theme_set(theme_bw())


# 2. species value --------------------------------------------------------

#--number of species found
# d2z <- 
#   read_csv("data/tidy_nuspecies.csv") %>% 
#   left_join(cents_eukey) %>% 
#   group_by(year, till_id, cctrt_id) %>% 
#   summarise(nu_sp = mean(nu_sp, na.rm = T)) %>% 
#   ungroup() %>% 
#   MakeNiceLabels(.)


d2a <- read_csv("data/tidy_communityvalue.csv")

#--means
d2 <- 
  d2a %>% 
  left_join(cents_eukey) %>% 
  group_by(year, till_id, cctrt_id) %>% 
  summarise(potval = mean(potval, na.rm = T)) %>% 
  ungroup() %>% 
  MakeNiceLabels(.)

p2 <- 
  d2 %>% 
  ggplot(aes(cctrt_nice, potval)) +
  geom_col(aes(fill = cctrt_nice,
                       alpha = till_nice),
           position = "dodge",
           color = "black") +
  # geom_text(data = d2z,
  #           aes(cctrt_nice, y = -1, label = nu_sp)) +
  scale_fill_manual(values = c( 
    "NoCC" = hue_nocc,
    "MixE" = hue_mixe,
    "MixM" = hue_mixm,
    "RadM" = hue_radm,
    "RadL" = hue_radl)) +
  guides(fill = "none") +
  facet_grid(.  ~ year) +
  labs(alpha = "Tillage system",
       y = "Potential ecosystem value\n(unitless)",
       x = "Cover crop") +
  theme(legend.direction  = "horizontal",
        legend.position = "top",
        legend.background = element_rect(color = "black"),
        legend.text       = element_text(size = 12),
        legend.title      = element_text(size = 14),
        axis.title        = element_text(size = 14),
        axis.text         = element_text(size = 12)) +
  th1


p2


# 4. alternative calculation w/rapsr 0 ------------------------------------

#--means
d2alt <- 
  d2a %>% 
  left_join(cents_eukey) %>% 
  group_by(year, till_id, cctrt_id) %>% 
  summarise(potval = mean(potval_0rapsr, na.rm = T)) %>% 
  ungroup() %>% 
  MakeNiceLabels(.)

p2orig <-
  p2 +
  labs(title = "Scenario where RASPR value is included",
       x = NULL)

p2alt <- 
  d2alt %>% 
  ggplot(aes(cctrt_nice, potval)) +
  geom_col(aes(fill = cctrt_nice,
               alpha = till_nice),
           position = "dodge",
           color = "black") +
  # geom_text(data = d2z,
  #           aes(cctrt_nice, y = -1, label = nu_sp)) +
  scale_fill_manual(values = c( 
    "NoCC" = hue_nocc,
    "MixE" = hue_mixe,
    "MixM" = hue_mixm,
    "RadM" = hue_radm,
    "RadL" = hue_radl)) +
  guides(fill = "none") +
  facet_grid(.  ~ year) +
  labs(alpha = "Tillage system",
       y = "Potential ecosystem value\n(unitless)",
       x = NULL,
       title = "Scenario where RAPSR value is set to 0",
       caption = "Note different y-axis scales") +
  theme(legend.direction  = "horizontal",
        legend.position = "top",
        legend.background = element_rect(color = "black"),
        legend.text       = element_text(size = 12),
        legend.title      = element_text(size = 14),
        axis.title        = element_text(size = 14),
        axis.text         = element_text(size = 12)) +
  th1

p2orig / p2alt + plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

ggsave("figs/sfig_community-value-sensitivity.png",
       height = 10, width = 10)
