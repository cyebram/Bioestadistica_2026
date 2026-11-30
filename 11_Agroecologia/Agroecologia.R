rm(list = ls())

# Calling libraries
library(tidyr)
library(dplyr)
library(ggplot2)
library(MuMIn)
library(DHARMa)
library(lme4)
library(lmerTest)
library(bestNormalize)
library(emmeans)

# Reading data
growth <- read.csv("Maiz_Growth.csv")
meta <- read.csv("Meta.csv")

# Growth ####
# Cleaning metadata information
meta |> 
  drop_na(ID) |>
  filter(Planta == "Maíz") |> 
  select(Concentración.Suelo.Donante.., Frass.MSN, Concentración.Frass.., R1, R2, R3, R4, R5, R6) |> 
  rename(Soil.Concentration = Concentración.Suelo.Donante..) |> 
  rename(Frass.Concentration = Concentración.Frass..) |> 
  rename(Frass.Type = Frass.MSN) |> 
  pivot_longer(4:9, names_to = "Rep", values_to = "ID") |> 
  select(!Rep) |> 
  mutate(Frass.Concentration = as.numeric(Frass.Concentration)) -> meta

# Joining growth with meta information
growth |> 
  left_join(meta, join_by(ID)) -> growth

# Plotting average height during the M3 measurements
growth |> 
  group_by(Soil.Concentration, Frass.Type, Frass.Concentration) |> 
  summarise(AverageM3 = mean(M3_height_cm, na.rm = T)) |> 
  mutate(AverageM3 = replace_na(AverageM3, 0)) |>
  arrange(Soil.Concentration, Frass.Concentration) |> 
  mutate(Soil.Concentration = factor(Soil.Concentration), Frass.Concentration = factor(Frass.Concentration)) |> 
  ggplot() +
    facet_wrap(. ~ Frass.Type) +
    geom_tile(aes(x=Soil.Concentration, y=Frass.Concentration, fill = AverageM3)) +
    scale_fill_gradient2(low = "white", mid = "yellow", high = "red", midpoint = mean(growth$M3_height_cm, na.rm = T)) +
    labs(x = "Concentración de suelo donante", y = "Concentración de Frass", fill = "Altura promedio (cm)") +
    theme_classic()

# Plotting height as a function of frass concentration
growth |>
  select(Soil.Concentration, Frass.Concentration, Frass.Type, M3_height_cm) |> 
  filter(Frass.Concentration < 100) |>
  bind_rows(growth %>% filter(Frass.Concentration == 0) %>% mutate(Frass.Type = "2.Húmedo")) |>
  bind_rows(growth %>% filter(Frass.Concentration == 0) %>% mutate(Frass.Type = "3.Seco")) |> 
  bind_rows(growth %>% filter(Frass.Concentration == 0) %>% mutate(Frass.Type = "4.Autoclavado")) |>
  filter(Frass.Type != "1.Control") |>
  select(Soil.Concentration, Frass.Concentration, Frass.Type, M3_height_cm) |> 
  drop_na() -> M3

M3 |>
  ggplot() +
    facet_wrap(. ~ Frass.Type) +
    geom_point(aes(x=Frass.Concentration, y=M3_height_cm, color = Frass.Type)) +
    geom_smooth(aes(x=Frass.Concentration, y=M3_height_cm, fill = Frass.Type), colour = "black") +
    labs(x = "Concentración de Frass", y = "Altura (cm)", fill = "Tipo de Frass", color = "Tipo de Frass") +
    theme_classic()

# Analyzing height during the M3 measurements using Linear Models
M3 |> 
  mutate(Frass.Concentration = factor(Frass.Concentration)) -> M3

m0 <- lm("M3_height_cm ~ 1", data = M3)
m1 <- lm("M3_height_cm ~ Soil.Concentration", data = M3)
m2 <- lm("M3_height_cm ~ Frass.Concentration", data = M3)
m3 <- lm("M3_height_cm ~ Frass.Type", data = M3)
m4 <- lm("M3_height_cm ~ Frass.Concentration + Frass.Type", data = M3)
m5 <- lm("M3_height_cm ~ Frass.Concentration * Frass.Type", data = M3)

# Comparing models
AIC(m0, m1, m2, m3, m4, m5)

# Checking model fit with Dharma
DHARMa::plotQQunif(simulateResiduals(fittedModel = m5))

# Viewing p values of the variables included
summary(m5)

# Doing posthoc analyses
emmeans(m5, pairwise ~ Frass.Type | Frass.Concentration)
emmeans(m5, pairwise ~ Frass.Concentration | Frass.Type)