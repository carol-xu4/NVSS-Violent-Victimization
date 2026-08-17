if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, ggthemes, readxl, data.table, gdata, ipumsr, matrixStats)

setwd("C:/Users/CarolXu/OneDrive - Cato Institute/Desktop/NVSS Violent Victimization")

# cross-checking variable names across years
mort2024 = fread("data/input/mortality2024us.csv")

nrow(mort2024)

names(mort2024)

mort2023 = fread("data/input/mortality2023us.csv")

nrow(mort2023)

names(mort2023)

mort2014 = fread("data/input/mort2014.csv")

nrow(mort2014) 

names(mort2014)

# zooming in on enicon and record columns
