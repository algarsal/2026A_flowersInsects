#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-hue)
#Trying to make the first graph Flower density per plot vs. Origin of plants (native, origin)

library(ggplot2)
library(dplyr)
library(tidyr)
library(multcompView)
library(broom)

load("Data/Flowers.Rdata")

#Nectar volume per plot vs. irrigation 

Plot_Nectar$nectar_per_plot
Plot_Nectar$Irrigation


d4 <- data.frame(
  nectar_per_plot = Plot_Nectar$nectar_per_plot,
  Irrigation = Plot_Nectar$Irrigation
)





