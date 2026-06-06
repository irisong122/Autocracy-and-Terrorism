library(readxl)
library(dplyr)
library(ggplot2)
library(tidyr)
library(tidyverse)
library(MASS)
library(ggeffects)
library(stringr)

terr_data <- read_excel("C:/Users/iriso/OneDrive/Desktop/School/INTA 4500/Project Folder/Data/globalterrorismdb_0522dist.xlsx")
dem_data <- read.csv("C:/Users/iriso/OneDrive/Desktop/School/INTA 4500/Project Folder/Data/V-Dem-CY-Full+Others-v15.csv")
gdp_data <- read.csv("C:/Users/iriso/OneDrive/Desktop/School/INTA 4500/Project Folder/Data/gdp.csv")
ert_data <- read.csv("C:/Users/iriso/OneDrive/Desktop/School/INTA 4500/Project Folder/Data/ert.csv")
pop_data <- read.csv("C:/Users/iriso/OneDrive/Desktop/School/INTA 4500/Project Folder/Data/pop.csv")


## Terrorism Graph #########################
terr_data %>% 
  group_by(iyear) %>% 
  count() %>% 
  ggplot(aes(x = iyear, y = n)) +
  geom_line(linewidth = 1, color = '#d12f2a') +
  theme_bw() +
  labs(
    title = "Number of Terrorist Attacks",
    x = "Year",
    y = "Count"
  )

## Cleaning ##############################

# clean terrorism data
terr <- terr_data %>% 
  group_by(country_txt, iyear) %>% 
  count() %>% 
  arrange(country_txt, iyear)

# clean democracy index data
dem <- dem_data %>% 
  dplyr::select(country_name, year, v2x_libdem, v2x_veracc_osp, v2x_diagacc_osp, v2x_horacc_osp) %>% 
  filter(year >= 1967)

dem <- dem %>% 
  mutate(country_name = case_when(
    country_name == "Burma/Myanmar" ~ "Myanmar",
    TRUE ~ country_name
  ))

data <- left_join(dem, terr, by = c("year" = "iyear", "country_name" = "country_txt"))
data$n[is.na(data$n)] <- 0

# clean autocratic regression data
ert <- ert_data %>% 
  dplyr::select(country_name, year, aut_ep, aut_ep_subreg) %>% 
  filter(year >= 1970)

ert <- ert %>% 
  mutate(country_name = case_when(
    country_name == "Burma/Myanmar" ~ "Myanmar",
    TRUE ~ country_name
  ))

data <- left_join(data, ert, by = c("country_name" = "country_name", "year" = "year"))

data <- data %>% 
  filter(aut_ep == 1) 

names(gdp_data)[5:ncol(gdp_data)] <- str_extract(names(gdp_data)[5:ncol(gdp_data)], "\\d{4}")
gdp <- gdp_data %>% 
  dplyr::select(Country, as.character(1970:2020)) %>% 
  pivot_longer(
    cols = as.character(1970:2020),
    names_to = "Year",
    values_to = "GDP"
  ) %>% 
  mutate(
    GDP = case_when(
      GDP == ".." ~ NA,
      TRUE ~ as.numeric(GDP)
    ),
    Year = as.numeric(Year)
  )

gdp <- gdp %>% 
  mutate(
    Country = case_when(
      Country == "Russian Federation" ~ "Russia",
      Country == "Bolivia (Plurinational State of)" ~ "Bolivia",
      Country == "Venezuela (Bolivarian Republic of)" ~ "Venezuela",
      Country == "U.R. of Tanzania: Mainland" ~ "Tanzania",
      Country == "D.R. of the Congo" ~ "Republic of the Congo",
      Country == "Syrian Arab Republic" ~ "Syria",
      Country == "Gambia" ~ "The Gambia",
      Country == "Lao People's DR" ~ "Laos",
      Country == "Republic of Moldova" ~ "Moldova",
      Country == "State of Palestine" ~ "Palestine/West Bank",
      Country == "China, Hong Kong SAR" ~ "Hong Kong",
      TRUE ~ Country
    )
  )

data <- left_join(data, gdp, by = c("country_name" = "Country", "year" = "Year"))

names(pop_data)[5:ncol(pop_data)] <- str_extract(names(pop_data)[5:ncol(pop_data)], "\\d{4}")
pop <- pop_data %>% 
  dplyr::select(Country, as.character(1970:2020)) %>% 
  pivot_longer(
    cols = as.character(1970:2020),
    names_to = "Year",
    values_to = "Pop"
  ) %>% 
  mutate(
    Pop = case_when(
      Pop == ".." ~ NA,
      TRUE ~ as.numeric(Pop)
    ),
    Year = as.numeric(Year)
  )

pop <- pop %>% 
  mutate(
    Country = case_when(
      Country == "Russian Federation" ~ "Russia",
      Country == "Bolivia (Plurinational State of)" ~ "Bolivia",
      Country == "Venezuela (Bolivarian Republic of)" ~ "Venezuela",
      Country == "U.R. of Tanzania: Mainland" ~ "Tanzania",
      Country == "D.R. of the Congo" ~ "Republic of the Congo",
      Country == "Syrian Arab Republic" ~ "Syria",
      Country == "Gambia" ~ "The Gambia",
      Country == "Lao People's DR" ~ "Laos",
      Country == "Republic of Moldova" ~ "Moldova",
      Country == "State of Palestine" ~ "Palestine/West Bank",
      Country == "China, Hong Kong SAR" ~ "Hong Kong",
      TRUE ~ Country
    )
  )

data <- left_join(data, pop, by = c("country_name" = "Country", "year" = "Year"))

data <- data %>% 
  mutate(
    gdp_per = (GDP * 1000000)/(Pop * 1000000),
    log_GDP = log(gdp_per),
    pop_mil = Pop * 1000000,
    log_pop = log(Pop)
  )


## Model ###############################
model <- glm.nb(n ~ v2x_veracc_osp + v2x_horacc_osp + v2x_diagacc_osp + aut_ep_subreg
                + (v2x_veracc_osp * aut_ep_subreg) + (v2x_horacc_osp * aut_ep_subreg) 
                + (v2x_diagacc_osp * aut_ep_subreg), data = data)
summary(model)

model <- glm.nb(n ~ v2x_veracc_osp + v2x_horacc_osp + v2x_diagacc_osp + aut_ep_subreg
                + (v2x_veracc_osp * aut_ep_subreg) + (v2x_horacc_osp * aut_ep_subreg) 
                + (v2x_diagacc_osp * aut_ep_subreg) + log_GDP + log_pop, data = data)
summary(model)

model3 <- glm.nb(n ~ v2x_veracc_osp + v2x_horacc_osp + v2x_diagacc_osp + aut_ep_subreg
                + (v2x_veracc_osp * aut_ep_subreg) + (v2x_horacc_osp * aut_ep_subreg) 
                + (v2x_diagacc_osp * aut_ep_subreg) + log_GDP + log_pop, data = data)
summary(model3)

# Generate predictions
pred_ver <- ggpredict(model, terms = c("v2x_veracc_osp", "aut_ep_subreg")) %>%
  mutate(type = "Vertical Accountability")

pred_hor <- ggpredict(model, terms = c("v2x_horacc_osp", "aut_ep_subreg")) %>%
  mutate(type = "Horizontal Accountability")

pred_hor <- ggpredict(model, terms = c("v2x_diagacc_osp", "aut_ep_subreg")) %>%
  mutate(type = "Diagonal Accountability")

p1 <- ggpredict(model, terms = c("v2x_veracc_osp", "aut_ep_subreg"))
p1$type <- "Vertical"

p2 <- ggpredict(model, terms = c("v2x_horacc_osp", "aut_ep_subreg"))
p2$type <- "Horizontal"

p3 <- ggpredict(model, terms = c("v2x_diagacc_osp", "aut_ep_subreg"))
p3$type <- "Diagonal"

# Combine into one dataframe

  
pred_combined <- bind_rows(p1, p2, p3)
pred_combined$type <- factor(pred_combined$type, c("Vertical", "Horizontal", "Diagonal"))

ggplot(pred_combined, aes(x = x, y = predicted, color = group, fill = group)) +
  geom_line(size = 1.1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), 
              alpha = 0.15, color = NA) +
  scale_color_manual(
    values = c("#104862", "#46b0e1"),
    labels = c("Autocratic Regression", "Democratic Regression")
  ) +
  scale_fill_manual(
    values = c("#104862", "#46b0e1"),
    labels = c("Autocratic Regression", "Democratic Regression")
  ) +
  facet_wrap(~ type, scales = "free_x") +
  labs(
    x = "Accountability Level",
    y = "Predicted Terrorism Events",
    color = "Autocratization",
    fill = "Autocratization",
    title = "Predicted Terrorism Across Accountability Types"
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 14, face = "bold"),
    legend.position = "bottom",
    strip.background =element_rect(fill="white")
  )