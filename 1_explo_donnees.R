
# Devoir de l'UE HAB904B Approches bayésiennes de la variabilité 

# Camille Arderius et Lison Chalier

# Article : Ozgul et al. (2009), Upper respiratory tract disease, force of infection, and 
# effects on survival of gopher tortoises, publié dans Ecological Applications


# Question : Le nombre de carapaces fraîches (moins de 40 mois d'ancienneté) 
# retrouvées augmente-t-il avec la séroprévalence de la maladie URTD dans une 
# population de tortues ?


# 1. IMPORTATION ET EXPLORATION ----


library(readr)
library(dplyr)
library(skimr)
library(ggplot2)

# Importation

df <- read_delim("C:/Users/camar/OneDrive/aEtudes Montpellier/2026-2027/Bayesien/projet3/gopher.csv", 
                     delim = ";", escape_double = FALSE, trim_ws = TRUE)

# Nettoyage du nom de la première colonne
names(df)[1] <- "Site"

View(df)

# Vérification
str(df)
head(df)
summary(df)

# Conversion des variables
df$Site <- as.factor(df$Site)
df$type <- as.factor(df$type)
df$year <- as.factor(df$year)
df$shells <- as.integer(df$shells)



# Nombre d'observations et valeurs manquantes
nrow(df)
colSums(is.na(df)) # il n'y a pas de valeurs manquantes

# Statistiques descriptives


df |>
  summarise(
    moyenne_shells = mean(shells),
    ecart_type_shells = sd(shells),
    min_shells = min(shells),
    max_shells = max(shells),
    moyenne_prev = mean(prev),
    ecart_type_prev = sd(prev),
    moyenne_area = mean(Area),
    moyenne_density = mean(density))


# Par année

df |>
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


# Par site 
df |>
  group_by(Site) |>
  summarise(
    total_shells = sum(shells),
    mean_shells = mean(shells),
    mean_prev = mean(prev),
    min_prev = min(prev),
    max_prev = max(prev)
  ) |>
  arrange(desc(total_shells))


# On a :
# 10 sites
# 3 années (2004, 2005 et 2006)
# 30 observations au total
# Une observation pour chaque combinaison site-année

# Au sein d'un même site, l'aire et la densité sont des constantes



# Nombre de carapaces par site et par année
ggplot(df, aes(x = Site, y = shells, fill = year)) +
  geom_col(position = "dodge") +
  labs(
    title = "Nombre de carapaces par site et par année",
    x = "Site",
    y = "Nombre de carapaces",
    fill = "Année"
  ) +
  theme_bw()



# Carte thermique

ggplot(df, aes(x = year, y = Site, fill = shells)) +
  geom_tile(color = "white") +
  geom_text(aes(label = shells), size = 4) +
  scale_fill_gradient(
    low = "white",
    high = "darkred"
  ) +
  labs(
    title = "Répartition des carapaces par site et par année",
    x = "Année",
    y = "Site",
    fill = "Carapaces"
  ) +
  theme_bw()


# Prévalence par site et par année

prev_resume <- df |> 
  select(-shells, -type, -Area, -density) |> 
  pivot_wider(
    names_from = year,      
    values_from = prev)

print(prev_resume)

# On observe que : 
# - CF présente une prévalence constamment élevée, supérieure à 70 %.
# - BS, FE et Ord présentent une prévalence très faible.
# - Certains sites présentent des variations importantes entre les années. C'est notamment le cas de FC et Old.
# - La prévalence de Cent diminue fortement entre 2005 et 2006.



# On reconvertit year en variable numérique

df$year <- as.integer(as.character(df$year))

ggplot(df, aes(
  x = year,
  y = prev,
  group = Site,
  color = Site
)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = 2004:2006) +
  labs(
    title = "Evolution de la prévalence par site",
    x = "Année",
    y = "Prévalence (%)",
    color = "Site"
  ) +
  theme_bw()



# carte thermique

ggplot(df, aes(x = year, y = Site, fill = prev)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(prev, 1)), size = 3.5) +
  scale_fill_gradient(
    low = "white",
    high = "darkblue"
  ) +
  labs(
    title = "Prévalence de la maladie par site et par année",
    x = "Année",
    y = "Site",
    fill = "Prévalence (%)"
  ) +
  theme_bw()


# Relation entre carapace et prévalence


ggplot(df, aes(x = prev, y = shells)) +
  geom_point(aes(color = Site), size = 3) +
  geom_smooth(
    aes(group = 1),
    method = "lm",
    se = TRUE,
    color = "black"
  ) +
  labs(
    title = "Relation entre prévalence et nombre de carapaces",
    x = "Prévalence (%)",
    y = "Nombre de carapaces fraîches",
    color = "Site"
  ) +
  theme_bw()


# Les données suggèrent une relation positive entre la prévalence et le nombre 
# de carapace même si la dispersion est élevée. l'intervalle de confiance à 95%
# de la pente de la droite est assez large, surtout pour les valeurs
# supérieures à 40%


# Il faudrait étudier la relation au sein d'un même site également

library(ggrepel)

ggplot(df, aes(x = prev, y = shells,
               color = Site, group = Site)) +
  geom_line(alpha = 0.7) +
  geom_point(size = 3) +
  geom_text_repel(aes(label = year),
                  show.legend = FALSE,
                  size = 3) +
  labs(
    title = "Relation entre prévalence et nombre de carapaces",
    subtitle = "Évolution au sein de chaque site entre 2004 et 2006",
    x = "Prévalence (%)",
    y = "Nombre de carapaces",
    color = "Site"
  ) +
  theme_minimal()


# Pour plus de lisibilité : 

ggplot(df, aes(x = prev, y = shells)) +
  geom_line(aes(group = Site), color = "grey50") +
  geom_point(aes(color = factor(year)), size = 3) +
  geom_text_repel(aes(label = year), size = 3) +
  facet_wrap(~ Site) +
  labs(
    title = "Relation prévalence – carapaces par site",
    x = "Prévalence (%)",
    y = "Nombre de carapaces",
    color = "Année"
  ) +
  theme_minimal()


# Exploration de la corrélation
cor_site <- df |>
  group_by(Site) |>
  summarise(
    correlation = cor(prev, shells),
    .groups = "drop"
  )

cor_site



# Visualisation de l'évolution du nombre de carapaces en parallèle de la prévalence

library(patchwork)

p1 <- ggplot(df, aes(
  x = year,
  y = shells,
  color = Site,
  group = Site
)) +
  geom_line() +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = 2004:2006) +
  labs(
    title = "Nombre de carapaces",
    x = NULL,
    y = "Carapaces"
  ) +
  theme_bw()

p2 <- ggplot(df, aes(
  x = year,
  y = prev,
  color = Site,
  group = Site
)) +
  geom_line() +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = 2004:2006) +
  labs(
    title = "Prévalence",
    x = "Année",
    y = "Prévalence (%)"
  ) +
  theme_bw()

p1 / p2



# Distribution du nombre de carapaces selon l'année


ggplot(df, aes(x = factor(year), y = shells)) +
  geom_boxplot(
    notch = TRUE,
    fill = "lightblue",
    color = "black"
  ) +
  geom_jitter(
    width = 0.08,
    height = 0,
    size = 2,
    alpha = 0.7
  ) +
  labs(
    title = "Distribution des carapaces selon l'année",
    x = "Année",
    y = "Nombre de carapaces"
  ) +
  theme_bw()


# Distribution de la prévalence selon l'année


ggplot(df, aes(x = factor(year), y = prev)) +
  geom_boxplot(
    notch = TRUE,
    fill = "lightgreen",
    color = "black"
  ) +
  geom_jitter(
    width = 0.08,
    height = 0,
    size = 2,
    alpha = 0.7
  ) +
  labs(
    title = "Distribution de la prévalence selon l'année",
    x = "Année",
    y = "Prévalence (%)"
  ) +
  theme_bw()


# Distribution du nombre de carapaces selon la prévalence (seuil à 25%)


df$prev_group <- ifelse(
  df$prev >= 25,
  "Forte prévalence",
  "Faible prévalence"
)

df$prev_group <- factor(
  df$prev_group,
  levels = c("Faible prévalence", "Forte prévalence")
)

ggplot(df, aes(x = prev_group, y = shells)) +
  geom_boxplot(
    notch = TRUE,
    fill = "lightyellow",
    color = "black"
  ) +
  geom_jitter(
    width = 0.08,
    height = 0,
    size = 2,
    alpha = 0.7
  ) +
  labs(
    title = "Nombre de carapaces selon le niveau de prévalence",
    x = "Niveau de prévalence",
    y = "Nombre de carapaces"
  ) +
  theme_bw()


