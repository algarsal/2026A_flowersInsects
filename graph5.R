#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-hue)
#Trying to make the pollen quantity per plot vs. irrigation treatment (full, partial)

library(ggplot2)
library(dplyr)
library(tidyr)
library(multcompView)
library(broom)

load("Data/Flowers.Rdata")
#pollen quantity per plot vs. irrigation treatment (full, partial)
Pollen_Flower$Pollen_per_plot
Pollen_Flower$Irrigation

Pollen_Plot$Pollen_per_plot
pollen_plot$Irrigation

d5 <- data.frame()
