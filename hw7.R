library(sf)
library(ggplot2)
library(tidyverse)

ukr <- st_read("ukr_admbnd_sspe_20250131_ab_shp/ukr_admbnda_adm1_sspe_20240416.shp")
regional_accounts <-  read_csv("regional_accounts.csv")

regional_sum <- regional_accounts |> 
  filter(Indicator == "Gross regional product") |> 
  group_by(Region) |> 
  summarise(value = sum(`2021`, na.rm = TRUE))

ukr <- ukr |> 
  mutate(oblast_name = toupper(ADM1_EN))

regional_sum <- regional_sum |> 
  mutate(oblast_name = toupper(Region))
ukr_map <- ukr |> 
  left_join(regional_sum, by = "oblast_name")

ggplot(ukr_map) +
  geom_sf(aes(fill = value)) +
  scale_fill_gradientn(
    colours = c("#d8f3dc", "#52b788", "#1b4332"),
    na.value = "grey90"
  ) +
  geom_sf_text(aes(label = ADM1_UA), size = 2.0, color = "black") +
  theme_void() +
  labs(
    title = "Gross Regional Product by Oblast, 2021",
    fill = "GRP"
  )

library(dplyr)
library(geogrid)

# 1. Створюємо hex grid для shapefile України
ukr_hex <- calculate_grid(shape = ukr, grid_type = "hexagonal", seed = 42)
ukr_hex_map <- assign_polygons(ukr, ukr_hex)

# 2. Додаємо дані по доходу
income_sum <- regional_accounts |>
  filter(Indicator == "Disposable income per capita") |>
  group_by(Region) |>
  summarise(value = mean(`2021`, na.rm = TRUE)) |>
  mutate(oblast_name = toupper(Region))

ukr_hex_data <- ukr_hex_map |>
  left_join(income_sum, by = "oblast_name")

# 3. Малюємо hex-карту
ggplot(ukr_hex_data) +
  geom_sf(aes(fill = value.y), color = "white", size = 0.2) +
  geom_sf_text(aes(label = ADM1_UA), size = 2, color = "black") +
  scale_fill_gradientn(
    colours = c("#d8f3dc", "#52b788", "#1b4332"),
    name = "Income (UAH)",
    na.value = "grey80"
  ) +
  theme_void() +
  labs(
    title = "Hex Map of Disposable Income per Capita (2021)",
    subtitle = "Each hexagon represents a Ukrainian oblast",
    caption = "Source: Regional Accounts"
  )
