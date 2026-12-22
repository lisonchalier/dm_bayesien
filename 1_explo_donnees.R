#Assignment HAB904B Bayesian Approaches to Variability

# Camille Arderius and Lison Chalier

# Article : Ozgul et al. (2009), Upper respiratory tract disease, force of infection, and 
# effects on survival of gopher tortoises, published in Ecological Applications


# Question: Does the number of fresh shells (less than 40 months old)
# found increase with the seroprevalence of URTD in a
# toirtoise population?


# 1. IMPORT AND EXPLORATION ----


library(readr)
library(dplyr)
library(skimr)
library(ggplot2)
library(tidyverse)

# Import

gopher <- read_delim("gopher.csv", delim = ";", 
                     escape_double = FALSE, trim_ws = TRUE)

# Clearing the name of the first column
names(gopher)[1] <- "Site"

View(gopher)

# Verification
str(gopher)
head(gopher)
summary(gopher)

# Variable conversion
gopher$Site <- as.factor(gopher$Site)
gopher$type <- as.factor(gopher$type)
gopher$year <- as.factor(gopher$year)
gopher$shells <- as.numeric(gopher$shells)



# Number of observations and missing values
nrow(gopher)
colSums(is.na(gopher)) # there are no missing values

# Descriptive statistics

gopher |>
  summarise(
    mean_shells = mean(shells),
    sd_shells = sd(shells),
    min_shells = min(shells),
    max_shells = max(shells),
    mean_prev = mean(prev),
    sd_prev = sd(prev),
    mean_area = mean(Area),
    mean_density = mean(density))


# Per year

gopher |>
  group_by(year) |>
  summarise(
    n = n(),
    mean_shells = mean(shells),
    sd_shells = sd(shells),
    median_shells = median(shells),
    mean_prev = mean(prev),
    sd_prev = sd(prev),
    median_prev = median(prev)
  )


# Per site 
gopher |>
  group_by(Site) |>
  summarise(
    total_shells = sum(shells),
    mean_shells = mean(shells),
    mean_prev = mean(prev),
    min_prev = min(prev),
    max_prev = max(prev)
  ) |>
  arrange(desc(total_shells))


# We have:
# 10 sites
# 3 years (2004, 2005 and 2006)
# 30 observations in total
# One observation for each site-year combination

# Within a single site, the area and density are constants



# Number of shells per site per year

ggplot(gopher, aes(x = Site, y = shells, fill = year)) +
  geom_col(position = "dodge") +
  labs(
    title = "Number of shells per site per year",
    x = "Site",
    y = "Number of shells",
    fill = "Year"
  ) +
  scale_y_discrete(breaks = seq(0, 9, 1))+
  theme_bw()


# Prevalence by site and by year

prev_resume <- gopher |> 
  select(-shells, -type, -Area, -density) |> 
  pivot_wider(
    names_from = year,      
    values_from = prev)

print(prev_resume)

# We note that:
# - CF has a consistently high prevalence, exceeding 70 per cent.
# - BS, FE and Ord have a very low prevalence.
# - Some sites show significant variations from year to year. This is particularly the case for FC and Old.
# - The prevalence of Cent fell sharply between 2005 and 2006.


# Graphical representation of changes in prevalence by site

gopher$year <- as.integer(as.character(gopher$year))

ggplot(gopher, aes(
  x = year,
  y = prev,
  group = Site,
  color = Site
)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = 2004:2006) +
  labs(
    title = "Changes in prevalence by site",
    x = "Year",
    y = "Prevalence (%)",
    color = "Site"
  ) +
  theme_bw()


# Relationship between carapace size and prevalence

library(ggpmisc)
gopher$shells <- as.integer(as.character(gopher$shells))

ggplot(gopher, aes(x = prev, y = shells)) +
  geom_point(aes(color = Site), size = 3) +
  geom_smooth(
    aes(group = 1),
    method = "lm",
    se = TRUE,
    color = "black"
  ) +
  stat_poly_eq(use_label("eq"))+
  labs(
    title = "Relationship between prevalence and the number of shells",
    x = "Prevalence (%)",
    y = "Number of fresh shells",
    color = "Site"
  ) +
  theme_bw()


# The data suggest a positive relationship between prevalence and the number
# of carapaces, even though the variation is high. The 95 per cent confidence interval
# for the slope of the line is quite wide, particularly for values
# above 40 per cent



# Investigating the correlation between prevalence and the number of shells
# within a single site

cor_site <- gopher |>
  group_by(Site) |>
  summarise(
    correlation = cor(prev, shells),
    .groups = "drop"
  )

cor_site



