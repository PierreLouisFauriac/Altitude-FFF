########## Packages utilisés ################################################

library(tidyverse)

########## Analyses préliminaires ###########################################


### noms des objets, rappel :
# bourdons = tableau complète : ID, infos envir, infos espèces
# bourdons.env = extration des informations envir : ID, enviro. Rappel, température en dixième de °C, cumul précip en dixième de mm.
# bourdons.sp = extraction des informations espèces : ID, espèces
# IDEM pour criquets, criquets.env, criquet.sp
# IDEM pour bourdons, bourdons.env, bourdons.sp

########### Exploration des données Espèces ##########

# richesse spécifique (S)
S.criquets = rowSums(criquets.sp2 > 0, na.rm = TRUE) #compte le nombre d'espèces par ligne
S.bourdons = rowSums(bourdons.sp2 > 0, na.rm = TRUE)
S.oiseaux = rowSums(oiseaux.sp2 > 0, na.rm = TRUE)

summary(S.criquets)
summary(S.bourdons)
summary(S.oiseaux)


# Répartition de la richesse spécifique par site (Graphique)
# hist(S.criquets) #version R base (simple)
# hist(S.bourdons)
# hist(S.oiseaux)

#criquets
ggplot() +
  geom_histogram(
    aes(x = S.criquets),
    binwidth = 1,
    fill = "darkseagreen3",
    color = "black"
  ) +
  theme_classic() +
  labs(
    title = "Distribution de la richesse spécifique (Criquets)",
    x = "Richesse spécifique",
    y = "Nombre de sites"
  )

#Bourdons
ggplot() +
  geom_histogram(
    aes(x = S.bourdons),
    binwidth = 1,
    fill = "darkseagreen3",
    color = "black"
  ) +
  theme_classic() +
  labs(
    title = "Distribution de la richesse spécifique (Bourdons)",
    x = "Richesse spécifique",
    y = "Nombre de sites"
  )

#Oiseaux
ggplot() +
  geom_histogram(
    aes(x = S.oiseaux),
    binwidth = 1,
    fill = "darkseagreen3",
    color = "black"
  ) +
  theme_classic() +
  labs(
    title = "Distribution de la richesse spécifique (Oiseaux)",
    x = "Richesse spécifique",
    y = "Nombre de sites"
  )

## Espèces les plus fréquentes
# Diagramme d'abondance cumulée décroissante par espèces
# Calcule de l'abondance cumulée et de la fréquence par taxons (bourdons, criquets, bourdons)

### construction des dataframes de communautés ###
names.bourdons <- colnames(bourdons.sp2)
abundance.bourdons <- colSums(bourdons.sp2, na.rm = TRUE)
frequency.bourdons <- colSums(bourdons.sp2 > 0, na.rm = TRUE)/92 #occurence divisée par nombre de sites.

abfreq.bourdons <- data.frame(
  names = names.bourdons,
  abundance = abundance.bourdons,
  frequency = frequency.bourdons
)

names.criquets <- colnames(criquets.sp2)
abundance.criquets <- colSums(criquets.sp2, na.rm = TRUE)
frequency.criquets <- colSums(criquets.sp2 > 0, na.rm = TRUE)/189 #occurence divisée par nombre de sites.

abfreq.criquets <- data.frame(
  names = names.criquets,
  abundance = abundance.criquets,
  frequency = frequency.criquets
)

names.oiseaux <- colnames(oiseaux.sp2)
abundance.oiseaux <- colSums(oiseaux.sp2, na.rm = TRUE)
frequency.oiseaux <- colSums(oiseaux.sp2 > 0, na.rm = TRUE)/2346 #occurence divisée par nombre de sites.

abfreq.oiseaux <- data.frame(
  names = names.oiseaux,
  abundance = abundance.oiseaux,
  frequency = frequency.oiseaux
)
### Graphiques d'abondances et de fréquences par communautés ###
abfreq.oiseaux %>%
  arrange(desc(abundance)) %>%
  slice_head(n = 20) %>%
  mutate(
    frequency_pct = frequency * 100, #passage de fréquence en %
    label = paste0(abundance, "  |  ",
                   round(frequency_pct, 1), "%") #création du label
  ) %>%
  ggplot(aes(x = reorder(names, abundance),
             y = abundance)) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = label),
    hjust = -0.1,
    size = 3
  ) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.20))) +
  theme_minimal() +
  labs(
    x = NULL,
    y = "Abondance cumulée (2346 relevés)",
    title = "Abondance cumulée et fréquence d'occurence des 20 espèces de oiseaux les plus communes"
  ) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text = element_text(color = "black")
  )


abfreq.criquets %>%
  arrange(desc(abundance)) %>%
  slice_head(n = 20) %>%
  mutate(
    frequency_pct = frequency * 100,
    label = paste0(abundance, "  |  ",
                   round(frequency_pct, 1), "%")
  ) %>%
  ggplot(aes(x = reorder(names, abundance),
             y = abundance)) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = label),
    hjust = -0.1,
    size = 3
  ) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.20))) +
  theme_minimal() +
  labs(
    x = NULL,
    y = "Abondance cumulée (189 relevés)",
    title = "Abondance cumulée et fréquence d'occurence des 20 espèces de criquets les plus communes"
  ) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text = element_text(color = "black")
  )

abfreq.bourdons %>%
  arrange(desc(abundance)) %>%
  slice_head(n = 20) %>%
  mutate(
    frequency_pct = frequency * 100,
    label = paste0(abundance, "  |  ",
                   round(frequency_pct, 1), "%")
  ) %>%
  ggplot(aes(x = reorder(names, abundance),
             y = abundance)) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = label),
    hjust = -0.1,
    size = 3
  ) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.20))) +
  theme_minimal() +
  labs(
    x = NULL,
    y = "Abondance cumulée (92 relevés)",
    title = "Abondance cumulée et fréquence d'occurence des 20 espèces de bourdons les plus communes"
  ) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text = element_text(color = "black")
  )

## Espèces les plus rares
# Diagramme d'abondance cumulée croissante par espèces
# Calcule de l'abondance cumulée et de la fréquence par taxons (bourdons, criquets, bourdons)

### Graphiques d'abondances et de fréquences par communautés ###
abfreq.oiseaux %>%
  arrange(abundance) %>%
  slice_head(n = 20) %>%
  mutate(
    frequency_pct = frequency * 100, #passage de fréquence en %
    label = paste0(abundance, "  |  ",
                   round(frequency_pct, 1), "%") #création du label
  ) %>%
  ggplot(aes(x = reorder(names, abundance),
             y = abundance)) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = label),
    hjust = -0.1,
    size = 3
  ) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.20))) +
  theme_minimal() +
  labs(
    x = NULL,
    y = "Abondance cumulée (2346 relevés)",
    title = "Abondance cumulée et fréquence d'occurence des 20 espèces de oiseaux les plus communes"
  ) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text = element_text(color = "black")
  )


abfreq.criquets %>%
  arrange(abundance) %>%
  slice_head(n = 20) %>%
  mutate(
    frequency_pct = frequency * 100,
    label = paste0(abundance, "  |  ",
                   round(frequency_pct, 1), "%")
  ) %>%
  ggplot(aes(x = reorder(names, abundance),
             y = abundance)) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = label),
    hjust = -0.1,
    size = 3
  ) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.20))) +
  theme_minimal() +
  labs(
    x = NULL,
    y = "Abondance cumulée (189 relevés)",
    title = "Abondance cumulée et fréquence d'occurence des 20 espèces de criquets les plus communes"
  ) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text = element_text(color = "black")
  )

abfreq.bourdons %>%
  arrange(abundance) %>%
  slice_head(n = 20) %>%
  mutate(
    frequency_pct = frequency * 100,
    label = paste0(abundance, "  |  ",
                   round(frequency_pct, 1), "%")
  ) %>%
  ggplot(aes(x = reorder(names, abundance),
             y = abundance)) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = label),
    hjust = -0.1,
    size = 3
  ) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.20))) +
  theme_minimal() +
  labs(
    x = NULL,
    y = "Abondance cumulée (92 relevés)",
    title = "Abondance cumulée et fréquence d'occurence des 20 espèces de bourdons les plus communes"
  ) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text = element_text(color = "black")
  )

## Espèces rares (fréquence < 5 %)
# fréquence = nb de sites où l'espèce est présente / nb total de sites

rares.oiseaux  <- abfreq.oiseaux  %>% filter(frequency < 0.05) %>% arrange(frequency)
rares.criquets <- abfreq.criquets %>% filter(frequency < 0.05) %>% arrange(frequency)
rares.bourdons <- abfreq.bourdons %>% filter(frequency < 0.05) %>% arrange(frequency)

# nombre d'espèces rares par taxon
nrow(rares.oiseaux)
nrow(rares.criquets)
nrow(rares.bourdons)

# liste des espèces rares (avec abondance et fréquence)
rares.oiseaux
rares.criquets
rares.bourdons

# tableau récapitulatif
tibble(
  taxon       = c("Oiseaux", "Criquets", "Bourdons"),
  nb_especes  = c(nrow(abfreq.oiseaux), nrow(abfreq.criquets), nrow(abfreq.bourdons)),
  nb_rares    = c(nrow(rares.oiseaux), nrow(rares.criquets), nrow(rares.bourdons))
) %>%
  mutate(pct_rares = round(100 * nb_rares / nb_especes, 1))


########### Exploration des données Environnementales ##########
### Conversion de température et précipitation en unités réelles
criquets.env2 = criquets.env2 %>%
  mutate(
    temperature2 = temperature /10,
    precipitation2 = precipitation /10
  )

oiseaux.env2 = oiseaux.env2 %>%
  mutate(
    temperature2 = temperature /10,
    precipitation2 = precipitation /10
  )

bourdons.env2 = bourdons.env2 %>%
  mutate(
    temperature2 = temperature /10,
    precipitation2 = precipitation /10
  )

### Distribution des variables environnemnetales (univarié)
summary(criquets.env2)
summary(oiseaux.env2)
summary(bourdons.env2)


### Graphiques : histogrammes
ggplot() +
  geom_histogram(
    aes(x = criquets.env2$temperature2),
    binwidth = 1,
    fill = "darkseagreen3",
    color = "black"
  ) +
  theme_classic() +
  labs(
    title = "Température moyenne des sites pour l'étude des criquets",
    x = "Température moyenne annuelle en °C",
    y = "Nombre de sites"
  )

ggplot() +
  geom_histogram(
    aes(x = criquets.env2$precipitation2),
    binwidth = 100,
    fill = "darkseagreen3",
    color = "black"
  ) +
  theme_classic() +
  labs(
    title = "Cumul des précipitations sur les sites pour l'étude des criquets",
    x = "Cumul annuel en millimètre",
    y = "Nombre de sites"
  )

ggplot() +
  geom_histogram(
    aes(x = bourdons.env2$temperature2),
    binwidth = 1,
    fill = "darkseagreen3",
    color = "black"
  ) +
  theme_classic() +
  labs(
    title = "Température moyenne des sites pour l'étude des bourdons",
    x = "Température moyenne annuelle en °C",
    y = "Nombre de sites"
  )

ggplot() +
  geom_histogram(
    aes(x = bourdons.env2$precipitation2),
    binwidth = 100,
    fill = "darkseagreen3",
    color = "black"
  ) +
  theme_classic() +
  labs(
    title = "Cumul des précipitations sur les sites pour l'étude des bourdons",
    x = "Cumul annuel en millimètre",
    y = "Nombre de sites"
  )

ggplot() +
  geom_histogram(
    aes(x = oiseaux.env2$temperature2),
    binwidth = 1,
    fill = "darkseagreen3",
    color = "black"
  ) +
  theme_classic() +
  labs(
    title = "Température moyenne des sites pour l'étude des oiseaux",
    x = "Température moyenne annuelle en °C",
    y = "Nombre de sites"
  )

ggplot() +
  geom_histogram(
    aes(x = oiseaux.env2$precipitation2),
    binwidth = 100,
    fill = "darkseagreen3",
    color = "black"
  ) +
  theme_classic() +
  labs(
    title = "Cumul des précipitations sur les sites pour l'étude des oiseaux",
    x = "Cumul annuel en millimètre",
    y = "Nombre de sites"
  )

ggplot() +
  geom_histogram(
    aes(x = criquets.env2$elevation),
    binwidth = 200,
    fill = "darkseagreen3",
    color = "black"
  ) +
  theme_classic() +
  labs(
    title = "Altitude des sites pour l'étude des criquets",
    x = "mètres",
    y = "Nombre de sites"
  )

ggplot() +
  geom_histogram(
    aes(x = bourdons.env2$elevation),
    binwidth = 100,
    fill = "darkseagreen3",
    color = "black"
  ) +
  theme_classic() +
  labs(
    title = "Altitude des sites pour l'étude des bourdons",
    x = "mètres",
    y = "Nombre de sites"
  )

ggplot() +
  geom_histogram(
    aes(x = oiseaux.env2$elevation),
    binwidth = 200,
    fill = "darkseagreen3",
    color = "black"
  ) +
  theme_classic() +
  labs(
    title = "Altitude des sites pour l'étude des oiseaux",
    x = "mètres",
    y = "Nombre de sites"
  )

## Richesse spécifique sur gradient altitudinale

### A FAIIIIIIIIIIIIIIIIIIIIIRE
