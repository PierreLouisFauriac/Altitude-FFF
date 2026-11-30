############################################################################# 
# HAB933B : Exploration avancées des données multidimensionnelles (EXADIM)  # 
#                               Script complet                              #
#         Pierre-Louis Fauriac, Pierre Frénois, Maxence Fouillade           #
#                               Novembre 2026                               #
#############################################################################

########## Packages utilisés ################################################
library(tidyverse)
library(patchwork)
library(ade4)
library(factoextra)
library(FactoMineR)
library(ggplot2)
library(vegan)

########## Données ##########################################################
########## Formatage des tableaux ##########################################################

### import des trois jeux de données
#NOTA : Déposer fichiers CSV dans sous-repertoire de travail nommé "donnees"

bourdons <- read.csv("./donnees/bourdons.csv")
criquets <- read.csv("./donnees/criquets.csv")
oiseaux <- read.csv("./donnees/oiseaux.csv")

## Suprression des données impossibles

# Suppression de la ligne avec un indice de Simpson de -0,25 du tableau oiseaux (valeure impossible)
oiseaux <- oiseaux %>%
  filter(SimpsonHabitat >= 0)


### Création des tableaux

# Nombre de sites (lignes) et nombre d'espèces + variables enviro (colonnes) 
dim(bourdons)
dim(criquets)
dim(oiseaux)

# noms de colonnes
names(bourdons)
names(criquets)
names(oiseaux)

# suppression des sites avec données manquantes
bourdons <- na.omit(bourdons)
criquets <- na.omit(criquets)
oiseaux <- na.omit(oiseaux)

# vérification de réussite
dim(bourdons)
dim(criquets)
dim(oiseaux)

# renommer les colonnes mal écrites

names(bourdons)[1:5] <- c("ID","elevation","SimpsonHabitat","temperature","precipitation")
# names(bourdons) pour contrôle


# NOTA BENE
# Colonne 1 : ID
# Colonnes 2 à 5 : Facteurs enviro


# Tableaux Sites x environnement (facteurs enviro)
bourdons.env <- bourdons[,c(1,2,3,4,5)]
criquets.env <- criquets[,c(1,2,3,4,5)]
oiseaux.env <- oiseaux[,c(1,2,3,4,5)]

# Tableaux Site x espèces
bourdons.sp <- bourdons[,-c(2,3,4,5)]
criquets.sp <- criquets[,-c(2,3,4,5)]
oiseaux.sp <- oiseaux[,-c(2,3,4,5)]


#Attribution des valeurs ID comme noms de lignes
rownames(oiseaux)= oiseaux$ID
rownames(oiseaux.env)= oiseaux.env$ID
rownames(oiseaux.sp)= oiseaux.sp$ID

oiseaux2 = oiseaux[,-1]
oiseaux.env2 = oiseaux.env[,-1]
oiseaux.sp2 = oiseaux.sp[,-1]

rownames(criquets)= criquets$ID
rownames(criquets.env)= criquets.env$ID
rownames(criquets.sp)= criquets.sp$ID

criquets2 = criquets[,-1]
criquets.env2 = criquets.env[,-1]
criquets.sp2 = criquets.sp[,-1]

rownames(bourdons)= bourdons$ID
rownames(bourdons.env)= bourdons.env$ID
rownames(bourdons.sp)= bourdons.sp$ID

bourdons2 = bourdons[,-1]
bourdons.env2 = bourdons.env[,-1]
bourdons.sp2 = bourdons.sp[,-1]

## suppression des tableaux obsolètes

liste = c("bourdons","bourdons.env","bourdons.env1","bourdons.sp","bourdons.sp1","bourdons1",
          "criquets","criquets.env","criquets.env1","criquets.sp","criquets.sp1","criquets1",  
          "oiseaux","oiseaux.env","oiseaux.env1","oiseaux.sp","oiseaux.sp1","oiseaux1"
)
rm(list = liste)
rm(liste)

## Vérifications

str(oiseaux.env2)
str(criquets.env2)
str(bourdons.env2)

summary(oiseaux.env2)
summary(bourdons.env2)
summary(criquets.env2)
########## Analyses préliminaires ###########################################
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

rich.bourdons <- tibble(elevation = criquets.env2$elevation, S = S.criquets)
rich.criquets <- tibble(elevation = bourdons.env2$elevation, S = S.bourdons)
rich.oiseaux <- tibble(elevation = oiseaux.env2$elevation,  S = S.oiseaux)
# Tableau richesse sépcifique x altitude

plot.rich.bourdons <- ggplot(rich.bourdons, aes(elevation, S)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") +  # Gam pour voir les variations de tendances
  theme_classic() +
  labs(x = "Altitude (m)", y = "Richesse spécifique",
       title = "Richesse spécifique des bourdons le long du gradient altitudinal")

plot.rich.criquets <- ggplot(rich.criquets, aes(elevation, S)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") +  # Gam pour voir les variations de tendances
  theme_classic() +
  labs(x = "Altitude (m)", y = "Richesse spécifique",
       title = "Richesse spécifique des criquets le long du gradient altitudinal")

plot.rich.oiseaux <- ggplot(rich.oiseaux, aes(elevation, S)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") +  # Gam pour voir les variations de tendances
  theme_classic() +
  labs(x = "Altitude (m)", y = "Richesse spécifique",
       title = "Richesse spécifique des oiseaux le long du gradient altitudinal")
# Graphique montrant les variations de richesses spécifiques, méthode exploratoire

# Enregistrement des graphiques pour rapport
ggsave(filename = "plot.rich.bourdons.png",
       plot     = plot.rich.bourdons,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

ggsave(filename = "plot.rich.criquets.png",
       plot     = plot.rich.criquets,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

ggsave(filename = "plot.rich.oiseaux.png",
       plot     = plot.rich.oiseaux,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")


#### Type de réponses des espèces aux variables ####

### Altitude
## Criquets

# 1. Passage au format long : une ligne = un site x une espèce
criquets_long <- criquets2 %>%
  pivot_longer(cols = -c(elevation, SimpsonHabitat, temperature, precipitation),
               names_to = "espece", values_to = "abondance")

# 2. Sélection des espèces présentes dans plus de 25 % des sites
especes_communes_criquets <- criquets_long %>%
  group_by(espece) %>%
  summarise(freq = mean(abondance > 0)) %>% # aide IA, je n'arrivais vraiement pas 
  filter(freq > 0.25)

criquets_communs <- criquets_long %>%
  filter(espece %in% especes_communes_criquets$espece)

# 3. Une figure, un graphique par espèce : abondance ~ altitude + courbe lissée gam
plot.criquets.alt <- ggplot(criquets_communs, aes(x = elevation, y = abondance)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") + # permet de lisser la réponse et de pondérer avec le nombre de site
  facet_wrap(~ espece, scales = "free_y") +
  labs(x = "Altitude (m)", y = "Abondance par site") +
  theme_bw()

## bourdons

# 1. Passage au format long : une ligne = un site x une espèce
bourdons_long <- bourdons2 %>%
  pivot_longer(cols = -c(elevation, SimpsonHabitat, temperature, precipitation),
               names_to = "espece", values_to = "abondance")

# 2. Sélection des espèces présentes dans plus de 25 % des sites
especes_communes_bourdons <- bourdons_long %>%
  group_by(espece) %>%
  summarise(freq = mean(abondance > 0)) %>% # aide IA, je n'arrivais vraiement pas 
  filter(freq > 0.25)

bourdons_communs <- bourdons_long %>%
  filter(espece %in% especes_communes_bourdons$espece)

# 3. Une figure, un graphique par espèce : abondance ~ altitude + courbe lissée gam
plot.bourdons.alt <- ggplot(bourdons_communs, aes(x = elevation, y = abondance)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") + # permet de lisser la réponse et de pondérer avec le nombre de site
  facet_wrap(~ espece, scales = "free_y") +
  labs(x = "Altitude (m)", y = "Abondance par site") +
  theme_bw()

## oiseaux

# 1. Passage au format long : une ligne = un site x une espèce
oiseaux_long <- oiseaux2 %>%
  pivot_longer(cols = -c(elevation, SimpsonHabitat, temperature, precipitation),
               names_to = "espece", values_to = "abondance")

# 2. Sélection des espèces présentes dans plus de 25 % des sites
especes_communes_oiseaux <- oiseaux_long %>%
  group_by(espece) %>%
  summarise(freq = mean(abondance > 0)) %>% # aide IA, je n'arrivais vraiement pas 
  filter(freq > 0.25)

oiseaux_communs <- oiseaux_long %>%
  filter(espece %in% especes_communes_oiseaux$espece)

# 3. Une figure, un graphique par espèce : abondance ~ altitude + courbe lissée gam
plot.oiseaux.alt <- ggplot(oiseaux_communs, aes(x = elevation, y = abondance)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") + # permet de lisser la réponse et de pondérer avec le nombre de site
  facet_wrap(~ espece, scales = "free_y") +
  labs(x = "Altitude (m)", y = "Abondance par site") +
  theme_bw()

# Conclusion : on voit que pour les 3 groupes les réponses des espèces face au 
# gradient environnementale sont plutôt unimodale.

# Enregistrement des graphiques pour rapport
ggsave(filename = "plot.oiseaux.alt.png",
       plot     = plot.oiseaux.alt,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

ggsave(filename = "plot.criquets.alt.png",
       plot     = plot.criquets.alt,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

ggsave(filename = "plot.bourdons.alt.png",
       plot     = plot.bourdons.alt,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

### SimpsonHabitat
## Criquets

# 1. Passage au format long : une ligne = un site x une espèce
criquets_long <- criquets2 %>%
  pivot_longer(cols = -c(elevation, SimpsonHabitat, temperature, precipitation),
               names_to = "espece", values_to = "abondance")

# 2. Sélection des espèces présentes dans plus de 25 % des sites
especes_communes_criquets <- criquets_long %>%
  group_by(espece) %>%
  summarise(freq = mean(abondance > 0)) %>% # aide IA, je n'arrivais vraiement pas 
  filter(freq > 0.25)

criquets_communs <- criquets_long %>%
  filter(espece %in% especes_communes_criquets$espece)

# 3. Une figure, un graphique par espèce : abondance ~ altitude + courbe lissée gam
plot.criquets.SimpsonHabitat <- ggplot(criquets_communs, aes(x = SimpsonHabitat, y = abondance)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") + # permet de lisser la réponse et de pondérer avec le nombre de site
  facet_wrap(~ espece, scales = "free_y") +
  labs(x = "SimpsonHabitat", y = "Abondance par site") +
  theme_bw()

## bourdons

# 1. Passage au format long : une ligne = un site x une espèce
bourdons_long <- bourdons2 %>%
  pivot_longer(cols = -c(elevation, SimpsonHabitat, temperature, precipitation),
               names_to = "espece", values_to = "abondance")

# 2. Sélection des espèces présentes dans plus de 25 % des sites
especes_communes_bourdons <- bourdons_long %>%
  group_by(espece) %>%
  summarise(freq = mean(abondance > 0)) %>% # aide IA, je n'arrivais vraiement pas 
  filter(freq > 0.25)

bourdons_communs <- bourdons_long %>%
  filter(espece %in% especes_communes_bourdons$espece)

# 3. Une figure, un graphique par espèce : abondance ~ altitude + courbe lissée gam
plot.bourdons.SimpsonHabitat <- ggplot(bourdons_communs, aes(x = SimpsonHabitat, y = abondance)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") + # permet de lisser la réponse et de pondérer avec le nombre de site
  facet_wrap(~ espece, scales = "free_y") +
  labs(x = "SimpsonHabitat", y = "Abondance par site") +
  theme_bw()

## oiseaux

# 1. Passage au format long : une ligne = un site x une espèce
oiseaux_long <- oiseaux2 %>%
  pivot_longer(cols = -c(elevation, SimpsonHabitat, temperature, precipitation),
               names_to = "espece", values_to = "abondance")

# 2. Sélection des espèces présentes dans plus de 25 % des sites
especes_communes_oiseaux <- oiseaux_long %>%
  group_by(espece) %>%
  summarise(freq = mean(abondance > 0)) %>% # aide IA, je n'arrivais vraiement pas 
  filter(freq > 0.25)

oiseaux_communs <- oiseaux_long %>%
  filter(espece %in% especes_communes_oiseaux$espece)

# 3. Une figure, un graphique par espèce : abondance ~ altitude + courbe lissée gam
plot.oiseaux.SimpsonHabitat <- ggplot(oiseaux_communs, aes(x = SimpsonHabitat, y = abondance)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") + # permet de lisser la réponse et de pondérer avec le nombre de site
  facet_wrap(~ espece, scales = "free_y") +
  labs(x = "SimpsonHabitat", y = "Abondance par site") +
  theme_bw()

# Conclusion : on voit que pour les 3 groupes les réponses des espèces face au 
# gradient environnementale sont plutôt unimodale.

# Enregistrement des graphiques pour rapport
ggsave(filename = "plot.oiseaux.SimpsonHabitat.png",
       plot     = plot.oiseaux.SimpsonHabitat,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

ggsave(filename = "plot.criquets.SimpsonHabitat.png",
       plot     = plot.criquets.SimpsonHabitat,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

ggsave(filename = "plot.bourdons.SimpsonHabitat.png",
       plot     = plot.bourdons.SimpsonHabitat,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

### tempéreature
## Criquets

# 1. Passage au format long : une ligne = un site x une espèce
criquets_long <- criquets2 %>%
  pivot_longer(cols = -c(elevation, SimpsonHabitat, temperature, precipitation),
               names_to = "espece", values_to = "abondance")

# 2. Sélection des espèces présentes dans plus de 25 % des sites
especes_communes_criquets <- criquets_long %>%
  group_by(espece) %>%
  summarise(freq = mean(abondance > 0)) %>% # aide IA, je n'arrivais vraiement pas 
  filter(freq > 0.25)

criquets_communs <- criquets_long %>%
  filter(espece %in% especes_communes_criquets$espece)

# 3. Une figure, un graphique par espèce : abondance ~ altitude + courbe lissée gam
plot.criquets.temperature <- ggplot(criquets_communs, aes(x = temperature, y = abondance)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") + # permet de lisser la réponse et de pondérer avec le nombre de site
  facet_wrap(~ espece, scales = "free_y") +
  labs(x = "temperature", y = "Abondance par site") +
  theme_bw()

## bourdons

# 1. Passage au format long : une ligne = un site x une espèce
bourdons_long <- bourdons2 %>%
  pivot_longer(cols = -c(elevation, SimpsonHabitat, temperature, precipitation),
               names_to = "espece", values_to = "abondance")

# 2. Sélection des espèces présentes dans plus de 25 % des sites
especes_communes_bourdons <- bourdons_long %>%
  group_by(espece) %>%
  summarise(freq = mean(abondance > 0)) %>% # aide IA, je n'arrivais vraiement pas 
  filter(freq > 0.25)

bourdons_communs <- bourdons_long %>%
  filter(espece %in% especes_communes_bourdons$espece)

# 3. Une figure, un graphique par espèce : abondance ~ altitude + courbe lissée gam
plot.bourdons.temperature <- ggplot(bourdons_communs, aes(x = temperature, y = abondance)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") + # permet de lisser la réponse et de pondérer avec le nombre de site
  facet_wrap(~ espece, scales = "free_y") +
  labs(x = "temperature", y = "Abondance par site") +
  theme_bw()

## oiseaux

# 1. Passage au format long : une ligne = un site x une espèce
oiseaux_long <- oiseaux2 %>%
  pivot_longer(cols = -c(elevation, SimpsonHabitat, temperature, precipitation),
               names_to = "espece", values_to = "abondance")

# 2. Sélection des espèces présentes dans plus de 25 % des sites
especes_communes_oiseaux <- oiseaux_long %>%
  group_by(espece) %>%
  summarise(freq = mean(abondance > 0)) %>% # aide IA, je n'arrivais vraiement pas 
  filter(freq > 0.25)

oiseaux_communs <- oiseaux_long %>%
  filter(espece %in% especes_communes_oiseaux$espece)

# 3. Une figure, un graphique par espèce : abondance ~ altitude + courbe lissée gam
plot.oiseaux.temperature <- ggplot(oiseaux_communs, aes(x = temperature, y = abondance)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") + # permet de lisser la réponse et de pondérer avec le nombre de site
  facet_wrap(~ espece, scales = "free_y") +
  labs(x = "temperature", y = "Abondance par site") +
  theme_bw()

# Conclusion : on voit que pour les 3 groupes les réponses des espèces face au 
# gradient environnementale sont plutôt unimodale.

# Enregistrement des graphiques pour rapport
ggsave(filename = "plot.oiseaux.temperature.png",
       plot     = plot.oiseaux.temperature,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

ggsave(filename = "plot.criquets.temperature.png",
       plot     = plot.criquets.temperature,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

ggsave(filename = "plot.bourdons.temperature.png",
       plot     = plot.bourdons.temperature,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

### precipitation
## Criquets

# 1. Passage au format long : une ligne = un site x une espèce
criquets_long <- criquets2 %>%
  pivot_longer(cols = -c(elevation, SimpsonHabitat, temperature, precipitation),
               names_to = "espece", values_to = "abondance")

# 2. Sélection des espèces présentes dans plus de 25 % des sites
especes_communes_criquets <- criquets_long %>%
  group_by(espece) %>%
  summarise(freq = mean(abondance > 0)) %>% # aide IA, je n'arrivais vraiement pas 
  filter(freq > 0.25)

criquets_communs <- criquets_long %>%
  filter(espece %in% especes_communes_criquets$espece)

# 3. Une figure, un graphique par espèce : abondance ~ altitude + courbe lissée gam
plot.criquets.precipitation <- ggplot(criquets_communs, aes(x = precipitation, y = abondance)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") + # permet de lisser la réponse et de pondérer avec le nombre de site
  facet_wrap(~ espece, scales = "free_y") +
  labs(x = "precipitation", y = "Abondance par site") +
  theme_bw()

## bourdons

# 1. Passage au format long : une ligne = un site x une espèce
bourdons_long <- bourdons2 %>%
  pivot_longer(cols = -c(elevation, SimpsonHabitat, temperature, precipitation),
               names_to = "espece", values_to = "abondance")

# 2. Sélection des espèces présentes dans plus de 25 % des sites
especes_communes_bourdons <- bourdons_long %>%
  group_by(espece) %>%
  summarise(freq = mean(abondance > 0)) %>% # aide IA, je n'arrivais vraiement pas 
  filter(freq > 0.25)

bourdons_communs <- bourdons_long %>%
  filter(espece %in% especes_communes_bourdons$espece)

# 3. Une figure, un graphique par espèce : abondance ~ altitude + courbe lissée gam
plot.bourdons.precipitation <- ggplot(bourdons_communs, aes(x = precipitation, y = abondance)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") + # permet de lisser la réponse et de pondérer avec le nombre de site
  facet_wrap(~ espece, scales = "free_y") +
  labs(x = "precipitation", y = "Abondance par site") +
  theme_bw()

## oiseaux

# 1. Passage au format long : une ligne = un site x une espèce
oiseaux_long <- oiseaux2 %>%
  pivot_longer(cols = -c(elevation, SimpsonHabitat, temperature, precipitation),
               names_to = "espece", values_to = "abondance")

# 2. Sélection des espèces présentes dans plus de 25 % des sites
especes_communes_oiseaux <- oiseaux_long %>%
  group_by(espece) %>%
  summarise(freq = mean(abondance > 0)) %>% # aide IA, je n'arrivais vraiement pas 
  filter(freq > 0.25)

oiseaux_communs <- oiseaux_long %>%
  filter(espece %in% especes_communes_oiseaux$espece)

# 3. Une figure, un graphique par espèce : abondance ~ altitude + courbe lissée gam
plot.oiseaux.precipitation <- ggplot(oiseaux_communs, aes(x = precipitation, y = abondance)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "gam", colour = "red") + # permet de lisser la réponse et de pondérer avec le nombre de site
  facet_wrap(~ espece, scales = "free_y") +
  labs(x = "precipitation", y = "Abondance par site") +
  theme_bw()

# Conclusion : on voit que pour les 3 groupes les réponses des espèces face au 
# gradient environnementale sont plutôt unimodale.

# Enregistrement des graphiques pour rapport
ggsave(filename = "plot.oiseaux.precipitation.png",
       plot     = plot.oiseaux.precipitation,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

ggsave(filename = "plot.criquets.precipitation.png",
       plot     = plot.criquets.precipitation,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

ggsave(filename = "plot.bourdons.precipitation.png",
       plot     = plot.bourdons.precipitation,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")


### Graphique finale
liste_plots <- list(
  plot.oiseaux.alt            + ggtitle("Oiseaux - Altitude"),
  plot.oiseaux.SimpsonHabitat + ggtitle("Oiseaux - Diversité d'habitats"),
  plot.oiseaux.temperature    + ggtitle("Oiseaux - Température"),
  plot.oiseaux.precipitation  + ggtitle("Oiseaux - Précipitations"),
  plot.criquets.alt            + ggtitle("Criquets - Altitude"),
  plot.criquets.SimpsonHabitat + ggtitle("Criquets - Diversité d'habitats"),
  plot.criquets.temperature    + ggtitle("Criquets - Température"),
  plot.criquets.precipitation  + ggtitle("Criquets - Précipitations"),
  plot.bourdons.alt            + ggtitle("Bourdons - Altitude"),
  plot.bourdons.SimpsonHabitat + ggtitle("Bourdons - Diversité d'habitats"),
  plot.bourdons.temperature    + ggtitle("Bourdons - Température"),
  plot.bourdons.precipitation  + ggtitle("Bourdons - Précipitations")
)

# 4 colonnes, donc 3 lignes (une par taxon)
figure_reponses <- wrap_plots(liste_plots, ncol = 4) &
  theme(plot.title  = element_text(size = 7, face = "bold"),
        strip.text  = element_text(size = 3),
        axis.text   = element_text(size = 3),
        axis.title  = element_text(size = 5),
        plot.margin = margin(2, 2, 2, 2))
# Aide IA pour les tailles des différents éléments

# Export en A4 paysage : 29,7 x 17 cm
ggsave("figure_reponses_especes_A4.png", figure_reponses,
       width = 29.7, height = 17, units = "cm", dpi = 300, bg = "white")
######### Analyses multivariées #############################################
########ACP#######################################################
### Criquets ###
## données
str(criquets.env2)

# ACP orthopteres
acp_orthos <- dudi.pca(criquets.env2, scannf = F, nf = 3)

# Composantes
acp_orthos_scr <- fviz_screeplot(acp_orthos, title = "Eboulis des valeurs propres de l'ACP", ylab = "% Inertie expliquée")
acp_orthos_scr
# Il faut prendre les domensions 1 (50%) et 2 (24%) et 3 (24%)

# Cercles de corrélation pour les 3 plans
acp_orthos_corcircle_1_2 <- fviz_pca_var(acp_orthos, axes = c(1, 2),
                                         title = "Variables - ACP sur variables environnementales (axes 1-2)",
                                         repel = TRUE)

acp_orthos_corcircle_1_3 <- fviz_pca_var(acp_orthos, axes = c(1, 3),
                                         title = "Variables - ACP sur variables environnementales (axes 1-3)",
                                         repel = TRUE)

acp_orthos_corcircle_2_3 <- fviz_pca_var(acp_orthos, axes = c(2, 3),
                                         title = "Variables - ACP sur variables environnementales (axes 2-3)",
                                         repel = TRUE)

acp_orthos_corcircle_1_2 # Oppose complètement élévation et température sur la dimension 1
# Oppose précipitation et SimpsonHabitat sur la dimlension 2

acp_orthos_corcircle_1_3 # Oppose complètement élévation et température sur la dimension 3
# Associe précipitation et SimpsonHabitat sur la dimension 3
acp_orthos_corcircle_2_3 # Rien de particulier

# Conclusion : c'est surtout l'élévation et la température qui sont opposés

### Bourdons
## Données
str(bourdons.env2)

# ACP bourdons
acp_bourdons <- dudi.pca(bourdons.env2, scannf = FALSE, nf = 3)

# Éboulis
acp_bourdons_scr <- fviz_screeplot(acp_bourdons,
                                   title = "Éboulis des valeurs propres de l'ACP (bourdons)",
                                   ylab = "% Inertie expliquée")
acp_bourdons_scr

# Cercles de corrélation pour les 3 plans
acp_bourdons_corcircle_1_2 <- fviz_pca_var(acp_bourdons, axes = c(1, 2),
                                           title = "Variables - ACP sur variables environnementales, bourdons (axes 1-2)",
                                           repel = TRUE)

acp_bourdons_corcircle_1_3 <- fviz_pca_var(acp_bourdons, axes = c(1, 3),
                                           title = "Variables - ACP sur variables environnementales, bourdons (axes 1-3)",
                                           repel = TRUE)

acp_bourdons_corcircle_2_3 <- fviz_pca_var(acp_bourdons, axes = c(2, 3),
                                           title = "Variables - ACP sur variables environnementales, bourdons (axes 2-3)",
                                           repel = TRUE)

acp_bourdons_corcircle_1_2
acp_bourdons_corcircle_1_3
acp_bourdons_corcircle_2_3

# même conclusion

### Oiseaux
## Données
str(oiseaux.env2)

# ACP oiseaux
acp_oiseaux <- dudi.pca(oiseaux.env2, scannf = FALSE, nf = 3)

# Éboulis
acp_oiseaux_scr <- fviz_screeplot(acp_oiseaux,
                                  title = "Éboulis des valeurs propres de l'ACP (oiseaux)",
                                  ylab = "% Inertie expliquée")
acp_oiseaux_scr

# Cercles de corrélation pour les 3 plans
acp_oiseaux_corcircle_1_2 <- fviz_pca_var(acp_oiseaux, axes = c(1, 2),
                                          title = "Variables - ACP sur variables environnementales, oiseaux (axes 1-2)",
                                          repel = TRUE)

acp_oiseaux_corcircle_1_3 <- fviz_pca_var(acp_oiseaux, axes = c(1, 3),
                                          title = "Variables - ACP sur variables environnementales, oiseaux (axes 1-3)",
                                          repel = TRUE)

acp_oiseaux_corcircle_2_3 <- fviz_pca_var(acp_oiseaux, axes = c(2, 3),
                                          title = "Variables - ACP sur variables environnementales, oiseaux (axes 2-3)",
                                          repel = TRUE)

acp_oiseaux_corcircle_1_2
acp_oiseaux_corcircle_1_3
acp_oiseaux_corcircle_2_3

# Même conclusion

#' Conclusion générale : pour les 3 communautés les conclusion sont les mêmes, soit l'élévation et la
#' température sont anti-corrélé. Plus l'élévation augmente plus la température diminue. Il n'y a pas
#' de lien claire entre precipitation et l'indice de Simpson des habitats, ces dernier ne sont absolument
#' pas corrélé aux température et élévation. Il faudra donc choisir entre température et élévation pour
#' les analyses pour éviter la colinéarité des variables. L'altitude étant un proxy de la température, et
#' la température étant le réel facteur abiotique influençant les conditions de vie des individus
#' c'est la température qui doit être utilisé.

fig1 <- acp_bourdons_corcircle_1_2 +
  labs(title = NULL)

ggsave(filename = "ACP_bourdons_cercle_1_2.png",
       plot     = fig,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

fig2 <- acp_bourdons_corcircle_1_3 +
  labs(title = NULL)

ggsave(filename = "ACP_bourdons_cercle_1_3.png",
       plot     = fig2,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

fig3 <- acp_bourdons_corcircle_2_3 +
  labs(title = NULL)

ggsave(filename = "ACP_bourdons_cercle_2_3.png",
       plot     = fig3,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")
#################AFC###################################################################

#############AFC - Bourdons#################
afc.bourd.1<-dudi.coa(bourdons.sp2,scannf = F, nf = 3)
## représentations graphiques :
fc1 <- fviz_ca(afc.bourd.1,col.row = "#3b528b",col.col = "#fde725",
               title = "AFC - Bourdons Cantabrie")
fc1
# Sites 82 et 92 très éloigné du reste.
bourdons.sp2["82", ]
bourdons.sp2["92", ]
# regroupent 60% de l'effectif de B.P Montanus, espèce rare. Donc artéfact satistique de Chi2

##### Solution 1 : Zoom sur l'AFC
fc1 <- fviz_ca(afc.bourd.1,col.row = "#3b528b",col.col = "#fde725", xlim = c(-3,2), ylim = c(-3,2),
               title = "AFC - Bourdons Cantabrie")
fc1

fc3 <- fviz_screeplot(afc.bourd.1, addlabels = TRUE,
                      title = "Eboulis des variances de l'AFC (AFC 1)",
                      xlab = "Dimensions (= composantes)",
                      ylab = "% d'inertie expliquée")
fc3
##### Solution 2 : suppression des sites problématiques
bourdons.sp3 <- bourdons.sp2[!(rownames(bourdons.sp2) %in% c("82", "92")), ] # AFC sans 82 ET 92
afc.bourd.2<-dudi.coa(bourdons.sp3,scannf = F, nf = 3)
fc1 <- fviz_ca(afc.bourd.2,col.row = "#3b528b",col.col = "#fde725",
               title = "AFC - Bourdons Cantabrie")
fc1

fc2 <- fviz_ca_row(afc.bourd.2,col.row = "#3b528b",
                   title = "AFC - Bourdons Cantabrie : sites")
fc2

fc3 <- fviz_screeplot(afc.bourd.2, addlabels = TRUE,
                      title = "Eboulis des variances de l'AFC",
                      xlab = "Dimensions (= composantes)",
                      ylab = "% d'inertie expliquée")
fc3



###AFC - Criquets
afc.criq<-dudi.coa(criquets.sp2,scannf = F, nf = 3)

fc1 <- fviz_ca(afc.criq,col.row = "#3b528b",col.col = "#fde725",
               title = "AFC - Criquets Cantabrie")
fc1

fc2 <- fviz_ca_row(afc.criq,col.row = "#3b528b",
                   title = "AFC - Criquets Cantabrie : sites")
fc2

fc3 <- fviz_screeplot(afc.criq, addlabels = TRUE,
                      title = "Eboulis des variances de l'AFC (AFC 2)",
                      xlab = "Dimensions (= composantes)",
                      ylab = "% d'inertie expliquée")
fc3
###AFC - Oiseaux
afc.ois.1<-dudi.coa(oiseaux.sp2,scannf = F, nf = 3)

fc1 <- fviz_ca(afc.ois.1,col.row = "#3b528b",col.col = "#fde725",
               title = "AFC - Oiseaux Cantabrie")
fc1
# 2188 largement éloigné de tout l'échantillon. Avec Larus michaelis associé.
oiseaux.sp2["2188",]
# Artefact statistuque lié à la rareté de L. michaelis dans le jeu de données. Pas de fondement écologique réel

##### Solution 1 : Zoom sur l'AFC
fc1 <- fviz_ca(afc.ois.1,col.row = "#3b528b",col.col = "#fde725", xlim = c(-3,3), ylim = c(-3,4),
               title = "AFC - Oiseaux")
fc1

fc2 <- fviz_ca_col(afc.ois.1, col.col = "#fde725", xlim = c(-3,3), ylim = c(-3,4),
                   title = "AFC - Oiseaux Cantabrie : espèces")
fc2

fc3 <- fviz_screeplot(afc.ois.1, addlabels = TRUE,
                      title = "Eboulis des variances de l'AFC (AFC 1)",
                      xlab = "Dimensions (= composantes)",
                      ylab = "% d'inertie expliquée")
fc3
##### Solution 2 : suppression des sites problématiques

oiseaux.sp3 <- oiseaux.sp2[!(rownames(oiseaux.sp2) %in% c("2188")), ] #AFC sans 2188
afc.ois.2<-dudi.coa(oiseaux.sp3,scannf = F, nf = 3)

fc1 <- fviz_ca(afc.ois.2,col.row = "#3b528b",col.col = "#fde725",
               title = "AFC - Oiseaux Cantabrie")
fc1

fc2 <- fviz_ca_row(afc.ois.2,col.row = "#3b528b",
                   title = "AFC - Oiseaux Cantabrie : sites")
fc2

fc3 <- fviz_screeplot(afc.ois.2, addlabels = TRUE,
                      title = "Eboulis des variances de l'AFC",
                      xlab = "Dimensions (= composantes)",
                      ylab = "% d'inertie expliquée")
fc3


############################ Création de beaux graphiques
### FactoMineR et Factoextra

### Calcul des AFC (tous taxons)
CA_bourd <- CA(bourdons.sp2, graph = F)
CA_criqu <- CA(criquets.sp2, graph = F)
CA_ois <- CA(oiseaux.sp2, graph = F)

### Graphiques - Bourdons
fviz_ca_biplot(
  CA_bourd,
  repel = TRUE,
  col.row = "#1B4F72",
  col.col = "#C0392B"
) +
  xlim(-3,3) +
  ylim(-2,2) +
  theme_minimal() +
  labs(title = "AFC — Sites et Espèces (bourdons)") # Biplot

fviz_ca_col(
  CA_bourd,
  repel = TRUE,
  col.col = "#C0392B"
) +
  xlim(-3,3) +
  ylim(-2,2) +
  theme_minimal() +
  labs(title = "AFC — Espèces (bourdons)") #Espèces seulement

### Graphiques - Oiseaux
fviz_ca_biplot(
  CA_ois,
  repel = TRUE,
  col.row = "#1B4F72",
  col.col = "#C0392B"
) +
  xlim(-3,3) +
  ylim(-4,4) +
  theme_minimal() +
  labs(title = "AFC — Sites et Espèces (oiseaux)") # Biplot (inexploitable)


fviz_ca_col(
  CA_ois,
  repel = TRUE,
) +
  xlim(-3,3) +
  ylim(-4,4) +
  theme_minimal() +
  labs(title = "AFC — Espèces (oiseaux)") #Espèces seulement

fviz_ca_col(
  CA_ois,
  repel = TRUE,
  select.col = list(contrib = 38) #Selection des 38 espèces les plus contributrices aux axes (1/3 de la communauté)
) +
  xlim(-3,3) +
  ylim(-4,4) +
  theme_minimal() +
  labs(title = "AFC — Espèces (oiseaux)") #Espèces seulement

### Graphiques - Criquets
fviz_ca_biplot(
  CA_criqu,
  repel = TRUE,
  col.row = "#1B4F72",
  col.col = "#C0392B"
) +
  theme_minimal() +
  labs(title = "AFC — Sites et Espèces (criquets)") # Biplot (inexploitable)

fviz_ca_col(
  CA_criqu,
  repel = TRUE,
  #select.col = list(contrib = 50) #Selection des 50 espèces les plus contributrices aux axes
) +
  theme_minimal() +
  labs(title = "AFC — Espèces (criquets)") #Espèces seulement
########################CCA############################################################################################
########## Set.seed #########################################################
set.seed(1234)

########## CCA ##############################################################

### Criquets ###
## CCA
cca_criquets <- cca(criquets.sp2~elevation + SimpsonHabitat + temperature + precipitation, data=criquets.env2)
cca_criquets
# inertia total : 7.2525
# inertia constrained : 10.86%
# inertia Unconstrained : part non expliqué

# Rank 4 : 4 variables explicatives

summary(cca_criquets)
# Importance of components = Proportion de l'inertie totale 
# - CCA1 = 7,95 %
# - CCA2 = 1,49 %

# Importance of components = Proportion de l'inertie contrainte uniquement
# - CCA1 = 73,2%
# - CCA2 = 13,74%

# --> CCA1 et CCA2 explique à eux deux la majorité de l'inertie contrainte

## Multicolinéarité
vif.cca(cca_criquets)
# Généralement il faut supprimer les varaibles avec une valeur supérieur à 10
# Cette valeur de 10 est sujette à interprétation, le valeur étant de 8 on décide
# de supprimer l'altitude que l'on considère comme étant un proxy de la température

## CCA v2
cca_criquets2 <- cca(criquets.sp2~SimpsonHabitat + temperature + precipitation, data=criquets.env2)
cca_criquets2
# inertia total : 7.25248
# inertia constrained : 9,5%
# inertia Unconstrained : part non expliqué

# Rank 3 : 3 variables explicatives

summary(cca_criquets2)
# Importance of components = Proportion de l'inertie totale 
# - CCA1 = 7,5 %
# - CCA2 = 1,2 %

# Importance of components = Proportion de l'inertie contrainte uniquement
# - CCA1 = 79%
# - CCA2 = 13,2%

# --> CCA1 et CCA2 explique à eux deux la majorité de l'inertie contrainte

RsquareAdj(cca_criquets2)
# la part expliqué passe à 7.9% ce qui reste correct

## Multicolinéarité
vif.cca(cca_criquets2)
# C'est bon

## Résultats statistiques
anova.cca(cca_criquets2)
# Pr(>F) = 0.001 - très peu de chance que les valeur observé sont dû au hasard
# Donc les variables environnementale explique 9,5% de la distribution des espèces de façon significative

anova.cca(cca_criquets2, by="margin")
# Pour chaque variable environnementale, il test l'effet des variables environnementales sur les données
# Df ChiSquare       F Pr(>F)    
# SimpsonHabitat   1    0.0701  1.9445  0.008 ** 
# temperature      1    0.4766 13.2152  0.001 ***
# precipitation    1    0.0877  2.4321  0.002 ** 
# Residual       182    6.5633     
# -> toutes les variables sont significatives

anova.cca(cca_criquets2, by="axis")
# CCA1 et CCA2 sont significatifs

## Grahiques
sc <- scores(cca_criquets2, choices = c(1,2),
             display = c("sites", "species", "bp"), scaling = 2)

ggplot() +
  geom_point(data = as.data.frame(sc$sites), aes(CCA1, CCA2), colour = "grey90", alpha = 0.5) +
  geom_text(data = as.data.frame(sc$species), aes(CCA1, CCA2, label = rownames(sc$species)),
            colour = "darkgreen", size = 3) +
  geom_segment(data = as.data.frame(sc$biplot), aes(x = 0, y = 0, xend = CCA1, yend = CCA2),
               arrow = arrow(length = unit(0.2, "cm")), colour = "red") +
  geom_text(data = as.data.frame(sc$biplot), aes(CCA1, CCA2, label = rownames(sc$biplot)),
            colour = "red", vjust = -0.5) +
  xlim(-3,3) +
  ylim(-3,3) +
  theme_bw()
# Aide IA


### Version avec filtrage espèce
# Part d'inertie totale expliquée par chaque axe contraint
ev <- round(100 * cca_criquets2$CCA$eig / cca_criquets2$tot.chi, 1)

# Nombre d'espèces à afficher
n_sp <- 12

# Espèces les mieux ajustées sur les axes 1-2
gof <- goodness(cca_criquets2, choices = 1:2, display = "species")[, 2]
top <- names(sort(gof, decreasing = TRUE))[1:n_sp]

sites <- as.data.frame(sc$sites)
sp    <- as.data.frame(sc$species)[top, ]
bp    <- as.data.frame(sc$biplot)

# Triplot allégé
cca_criquet_plot <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey70") +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey70") +
  geom_point(data = sites, aes(CCA1, CCA2), colour = "grey90", alpha = 0.5) +
  geom_text(data = sp, aes(CCA1, CCA2, label = rownames(sp)),
            colour = "darkgreen", size = 3) +
  geom_segment(data = bp, aes(x = 0, y = 0, xend = CCA1, yend = CCA2),
               arrow = arrow(length = unit(0.2, "cm")), colour = "red") +
  geom_text(data = bp, aes(CCA1, CCA2, label = rownames(bp)),
            colour = "red", vjust = -0.5) +
  xlim(-3, 3) +
  ylim(-3, 3) +
  labs(x = paste0("CCA1 (", ev[1], " %)"),
       y = paste0("CCA2 (", ev[2], " %)"),
       title = paste0("CCA - ", n_sp, " espèces les mieux expliquées (scaling 2)")) +
  theme_bw()

ggsave(filename = "cca_criquet_plot.png",
       plot     = cca_criquet_plot,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

# Conclusion : La structure des communauté de criquets est expliqué à 11% par la
# température, l'hétérogénéité des habitats, l'élévation et les pricipitation de manière significative

### bourdons ###
## CCA
cca_bourdons <- cca(bourdons.sp2~elevation + SimpsonHabitat + temperature + precipitation, data=bourdons.env2)
cca_bourdons
# inertia total : 4.7808 
# inertia constrained : 14,7%
# inertia Unconstrained : part non expliqué

# Rank 4 : 4 variables explicatives

summary(cca_bourdons)

# Importance of components = Proportion de l'inertie totale 
# - CCA1 = 10,6 %
# - CCA2 = 1,98 %

# Importance of components = Proportion de l'inertie contrainte uniquement
# - CCA1 = 72,5%
# - CCA2 = 13,5%

# --> CCA1 et CCA2 explique à eux deux la majorité de l'inertie contrainte

## Multicolinéarité
vif.cca(cca_bourdons)
# Généralement il faut supprimer les varaibles avec une valeur supérieur à 10
# Ici on supprime donc élévation qui a une valeur de 82.

## CCA v2
cca_bourdons2 <- cca(bourdons.sp2~SimpsonHabitat + temperature + precipitation, data=bourdons.env2)
cca_bourdons2

# inertia total : 4.7808    
# inertia constrained : 13,2%
# inertia Unconstrained : part non expliqué

# Rank 3 : 3 variables explicatives

summary(cca_bourdons2)

# Importance of components = Proportion de l'inertie totale 
# - CCA1 = 10,4 %
# - CCA2 = 1,63 %

# Importance of components = Proportion de l'inertie contrainte uniquement
# - CCA1 = 79%
# - CCA2 = 12,4%

# --> CCA1 et CCA2 explique à eux deux la majorité de l'inertie contrainte

RsquareAdj(cca_bourdons2)
# la part expliqué passe à 10.4% ce qui reste correct

## Multicolinéarité
vif.cca(cca_bourdons2)
# C'est bon

## Résultats statistiques
anova.cca(cca_bourdons2)
# Pr(>F) = 0.001 - très peu de chance que les valeur observé sont dû au hasard
# Donc les variables environnementale explique 13,2% de la distribution des espèces de façon significative

anova.cca(cca_bourdons2, by="margin") # margin pour que l'ordre des variables n'influence pas les résultats
# Pour chaque variable environnementale, il test l'effet des variables environnementales sur les données
# Df ChiSquare      F Pr(>F)    
# SimpsonHabitat  1    0.0602 1.2759  0.152    
# temperature     1    0.4286 9.0896  0.001 ***
# precipitation   1    0.0790 1.6763  0.025 *  
# Residual       88    4.1493    
# -> température et précipitation sont significatif

anova.cca(cca_bourdons2, by="axis")
# CCA1 est significatif et CCA2 l'est presque (Pr(>F) = 0.078)

## Grahiques
sc <- scores(cca_bourdons2, choices = c(1,2),
             display = c("sites", "species", "bp"), scaling = 2)

ggplot() +
  geom_point(data = as.data.frame(sc$sites), aes(CCA1, CCA2), colour = "grey90") +
  geom_text(data = as.data.frame(sc$species), aes(CCA1, CCA2, label = rownames(sc$species)),
            colour = "darkgreen", size = 3) +
  geom_segment(data = as.data.frame(sc$biplot), aes(x = 0, y = 0, xend = CCA1, yend = CCA2),
               arrow = arrow(length = unit(0.2, "cm")), colour = "red") +
  geom_text(data = as.data.frame(sc$biplot), aes(CCA1, CCA2, label = rownames(sc$biplot)),
            colour = "red", vjust = -0.5) +
  xlim(-3, 3) +
  ylim(-3, 3) +
  theme_bw()

### Version avec filtrage espèce
# Part d'inertie totale expliquée par chaque axe contraint
ev <- round(100 * cca_bourdons2$CCA$eig / cca_bourdons2$tot.chi, 1)

# Nombre d'espèces à afficher
n_sp <- 12

# Espèces les mieux ajustées sur les axes 1-2
gof <- goodness(cca_bourdons2, choices = 1:2, display = "species")[, 2]
top <- names(sort(gof, decreasing = TRUE))[1:n_sp]

sites <- as.data.frame(sc$sites)
sp    <- as.data.frame(sc$species)[top, ]
bp    <- as.data.frame(sc$biplot)

# Triplot allégé
cca_bourdons_plot <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey70") +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey70") +
  geom_point(data = sites, aes(CCA1, CCA2), colour = "grey90", alpha = 0.5) +
  geom_text(data = sp, aes(CCA1, CCA2, label = rownames(sp)),
            colour = "darkgreen", size = 3) +
  geom_segment(data = bp, aes(x = 0, y = 0, xend = CCA1, yend = CCA2),
               arrow = arrow(length = unit(0.2, "cm")), colour = "red") +
  geom_text(data = bp, aes(CCA1, CCA2, label = rownames(bp)),
            colour = "red", vjust = -0.5) +
  xlim(-3, 3) +
  ylim(-3, 3) +
  labs(x = paste0("CCA1 (", ev[1], " %)"),
       y = paste0("CCA2 (", ev[2], " %)"),
       title = paste0("CCA - ", n_sp, " espèces les mieux expliquées (scaling 2)")) +
  theme_bw()

ggsave(filename = "cca_bourdons_plot.png",
       plot     = cca_bourdons_plot,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

# Conclusion : La structure des communauté de bourdons est expliqué à 13,2% par la
# température, l'hétérogénéité des habitats et les précipitation de manière significative

### oiseaux ###
## CCA
cca_oiseaux <- cca(oiseaux.sp2~elevation + SimpsonHabitat + temperature + precipitation, data=oiseaux.env2)
cca_oiseaux
# inertia total : 20.28819
# inertia constrained : 3%
# inertia Unconstrained : part non expliqué

# Rank 4 : 4 variables explicatives

summary(cca_oiseaux)

# Importance of components = Proportion de l'inertie totale 
# - CCA1 = 2,16 %
# - CCA2 = 0,816 %

# Importance of components = Proportion de l'inertie contrainte uniquement
# - CCA1 = 66,32%
# - CCA2 = 25,04%

# --> CCA1 et CCA2 explique à eux deux la majorité de l'inertie contrainte

## Multicolinéarité
vif.cca(cca_oiseaux)
# Généralement il faut supprimer les varaibles avec une valeur supérieur à 10
# Ici on enlève donc températue qui est à 11, arguement dans la partie résultat
# du rapport.

## CCA v2
cca_oiseaux2 <- cca(oiseaux.sp2~SimpsonHabitat + elevation + precipitation, data=oiseaux.env2)
cca_oiseaux2
# inertia total : 20.28819
# inertia constrained : 3%
# inertia Unconstrained : part non expliqué

# Rank 3 : 3 variables explicatives

summary(cca_oiseaux2)

# Importance of components = Proportion de l'inertie totale 
# - CCA1 = 2 %
# - CCA2 = 0,81 %

# Importance of components = Proportion de l'inertie contrainte uniquement
# - CCA1 = 68,3%
# - CCA2 = 25,96%

# --> CCA1 et CCA2 explique à eux deux la majorité de l'inertie contrainte

RsquareAdj(cca_oiseaux2)
# la part expliqué passe à 2.9% ce qui très bon


## Multicolinéarité
vif.cca(cca_oiseaux2)
# c'est bon

## Résultats statistiques
anova.cca(cca_oiseaux2)
# Pr(>F) = 0.001 - très peu de chance que les valeur observé sont dû au hasard
# Donc les variables environnementale explique 3% de la distribution des espèces de façon significative

anova.cca(cca_oiseaux2, by="margin")
# Pour chaque variable environnementale, il test l'effet des variables environnementales sur les données

# Df ChiSquare       F Pr(>F)    
# SimpsonHabitat    1    0.1429 16.7907  0.001 ***
# elevation         1    0.3846 45.1963  0.001 ***
# precipitation     1    0.0763  8.9692  0.001 ***
# Residual       2309   19.6461 
# -> toutes les variables sont significatives

anova.cca(cca_oiseaux2, by="axis")
# Comme prévu CCA1 et CCA2 sont significatifs

## Grahiques

sc <- scores(cca_oiseaux2, choices = c(1,2),
             display = c("sites", "species", "bp"), scaling = 2)

ggplot() +
  geom_text(data = as.data.frame(sc$species), aes(CCA1, CCA2, label = rownames(sc$species)),
            colour = "darkgreen", size = 3) +
  geom_segment(data = as.data.frame(sc$biplot), aes(x = 0, y = 0, xend = CCA1, yend = CCA2),
               arrow = arrow(length = unit(0.2, "cm")), colour = "red") +
  geom_text(data = as.data.frame(sc$biplot), aes(CCA1, CCA2, label = rownames(sc$biplot)),
            colour = "red", vjust = -0.5) +
  xlim(-3,3) +
  ylim(-3,3) +
  theme_bw()


### Version avec filtrage espèce
# Part d'inertie totale expliquée par chaque axe contraint
ev <- round(100 * cca_oiseaux2$CCA$eig / cca_oiseaux2$tot.chi, 1)

# Nombre d'espèces à afficher
n_sp <- 30

# Espèces les mieux ajustées sur les axes 1-2
gof <- goodness(cca_oiseaux2, choices = 1:2, display = "species")[, 2]
top <- names(sort(gof, decreasing = TRUE))[1:n_sp]

sites <- as.data.frame(sc$sites)
sp    <- as.data.frame(sc$species)[top, ]
bp    <- as.data.frame(sc$biplot)

# Triplot allégé
cca_oiseaux_plot <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey70") +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey70") +
  geom_point(data = sites, aes(CCA1, CCA2), colour = "grey90", alpha = 0.5) +
  geom_text(data = sp, aes(CCA1, CCA2, label = rownames(sp)),
            colour = "darkgreen", size = 3) +
  geom_segment(data = bp, aes(x = 0, y = 0, xend = CCA1, yend = CCA2),
               arrow = arrow(length = unit(0.2, "cm")), colour = "red") +
  geom_text(data = bp, aes(CCA1, CCA2, label = rownames(bp)),
            colour = "red", vjust = -0.5) +
  xlim(-3, 3) +
  ylim(-3, 3) +
  labs(x = paste0("CCA1 (", ev[1], " %)"),
       y = paste0("CCA2 (", ev[2], " %)"),
       title = paste0("CCA - ", n_sp, " espèces les mieux expliquées (scaling 2)")) +
  theme_bw()

ggsave(filename = "cca_oiseaux_plot.png",
       plot     = cca_oiseaux_plot,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

# Conclusion : La structure des communauté d'oiseaux est expliqué à 3% par la
# élévation, l'hétérogénéité des habitats et les pricipitation de manière significative
###########################RDA#########################################################################
#### Criquets ####

## 1.
criquets.sp2.hel <- decostand(criquets.sp2, method = "hellinger")
criquets.env2.scl   <- as.data.frame(scale(criquets.env2))

## 2.
rda.criquets <- rda(criquets.sp2.hel ~ ., data = criquets.env2.scl)
rda.criquets
# Petite inertie totale (0.6493) et 17.37% expliqué
summary(rda.criquets)

# Colinéarité entre variables explicatives (VIF > 10 = problème)
vif.cca(rda.criquets)
# Ici on supprime donc élévation qui a une valeur de 8.

rda.criquetsV2 <- rda(criquets.sp2.hel ~ SimpsonHabitat + temperature + precipitation, data = criquets.env2.scl)
rda.criquetsV2
# Petite inertie totale (0.6493) et 15.57% expliqué
summary(rda.criquetsV2)

# Part de variance expliquée (R² ajusté = la valeur à rapporter)
RsquareAdj(rda.criquetsV2)
# R carré adj est de 0.1417354, cela reste une bonne part expliqué

# Tests par permutation
anova(rda.criquetsV2, permutations = 999)                 # modèle global
# La rda explique de manière significative les 15.57 % de l'inertie contrainte

anova(rda.criquetsV2, by = "axis",   permutations = 999)  # axes canoniques
# Df Variance       F Pr(>F)    
# RDA1       1  0.08739 29.0138  0.001 ***
# RDA2       1  0.00961  3.2077  0.007 ** 
# RDA3       1  0.00406  1.3620  0.169    
# Residual 182  0.54820      
# On peut garder les 2 premières composantes

anova(rda.criquetsV2, by = "margin", permutations = 999)  # chaque variable
# Df Variance       F Pr(>F)    
# SimpsonHabitat   1  0.00741  2.4615  0.012 *  
# temperature      1  0.07783 25.8395  0.001 ***
# precipitation    1  0.00957  3.1777  0.003 ** 
# Residual       182  0.54820            
# Toutes les variables sont significatives, la température semble expliqué la
# majeure partie

## 3.
ev.criquets <- round(100 * rda.criquetsV2$CCA$eig / rda.criquetsV2$tot.chi, 1)

plot(rda.criquetsV2, scaling = 2, type = "n",
     xlab = paste0("RDA1 (", ev.criquets[1], " %)"),
     ylab = paste0("RDA2 (", ev.criquets[2], " %)"),
     main = "RDA - criquets (Hellinger, scaling 2)")
points(rda.criquetsV2, display = "sites", scaling = 2, pch = 19, col = "grey50")
text(rda.criquetsV2,   display = "species", scaling = 2, col = "darkred", cex = 0.7)
text(rda.criquetsV2,   display = "bp",      scaling = 2, col = "navy",    cex = 0.9)

# Version plus lisible : n'afficher que les espèces les mieux ajustées
gof <- goodness(rda.criquetsV2, choices = 1:2, display = "species")[, 2]
top <- names(sort(gof, decreasing = TRUE))[1:12]
sp  <- scores(rda.criquetsV2, display = "species", scaling = 2)[top, ]
plot(rda.criquetsV2, scaling = 2, display = c("sites", "bp"),
     main = "RDA - 12 espèces les mieux expliquées")
text(sp[, 1], sp[, 2], labels = rownames(sp), col = "darkred", cex = 0.75)

#### bourdons ####

## 1.
bourdons.sp2.hel <- decostand(bourdons.sp2, method = "hellinger")
bourdons.env2.scl   <- as.data.frame(scale(bourdons.env2))

## 2.
rda.bourdons <- rda(bourdons.sp2.hel ~ ., data = bourdons.env2.scl)
rda.bourdons
# Petite inertie totale (0.6382) et 25.76% expliqué
summary(rda.bourdons)

# Colinéarité entre variables explicatives (VIF > 10 = problème)
vif.cca(rda.bourdons)
# Ici on supprime donc élévation qui a une valeur de 82.

rda.bourdonsV2 <- rda(bourdons.sp2.hel ~ SimpsonHabitat + temperature + precipitation, data = bourdons.env2.scl)
rda.bourdonsV2
# Petite inertie totale (0.6382) et 24.90% expliqué
summary(rda.bourdonsV2)

# Part de variance expliquée (R² ajusté = la valeur à rapporter)
RsquareAdj(rda.bourdonsV2)
# R carré adj est de 0.2233694, cela reste une bonne part expliqué

# Tests par permutation
anova(rda.bourdonsV2, permutations = 999)                 # modèle global
# La rda explique de manière significative les 24.90 % de l'inertie contrainte

anova(rda.bourdonsV2, by = "axis",   permutations = 999)  # axes canoniques
# Df Variance       F Pr(>F)    
# RDA1      1  0.13964 25.6360  0.001 ***
# RDA2      1  0.01184  2.1979  0.039 *  
# RDA3      1  0.00743  1.3946  0.149    
# Residual 88  0.47934       
# On peut garder les 2 premières composantes

anova(rda.bourdonsV2, by = "margin", permutations = 999)  # chaque variable
# Df Variance       F Pr(>F)    
# SimpsonHabitat  1  0.00793  1.4551  0.140    
# temperature     1  0.12763 23.4310  0.001 ***
# precipitation   1  0.01532  2.8129  0.007 ** 
# Residual       88  0.47934               
# Toutes les variables sont significatives, la température semble expliqué la
# majeure partie

## 3.
ev.bourdons <- round(100 * rda.bourdonsV2$CCA$eig / rda.bourdonsV2$tot.chi, 1)

plot(rda.bourdonsV2, scaling = 2, type = "n",
     xlab = paste0("RDA1 (", ev.bourdons[1], " %)"),
     ylab = paste0("RDA2 (", ev.bourdons[2], " %)"),
     main = "RDA - bourdons (Hellinger, scaling 2)")
points(rda.bourdonsV2, display = "sites", scaling = 2, pch = 19, col = "grey50")
text(rda.bourdonsV2,   display = "species", scaling = 2, col = "darkred", cex = 0.7)
text(rda.bourdonsV2,   display = "bp",      scaling = 2, col = "navy",    cex = 0.9)

# Version plus lisible : n'afficher que les espèces les mieux ajustées
gof <- goodness(rda.bourdonsV2, choices = 1:2, display = "species")[, 2]
top <- names(sort(gof, decreasing = TRUE))[1:12]
sp  <- scores(rda.bourdonsV2, display = "species", scaling = 2)[top, ]
plot(rda.bourdonsV2, scaling = 2, display = c("sites", "bp"),
     main = "RDA - 12 espèces les mieux expliquées")
text(sp[, 1], sp[, 2], labels = rownames(sp), col = "darkred", cex = 0.75)

#### oiseaux ####

## 1.
oiseaux.sp2.hel <- decostand(oiseaux.sp2, method = "hellinger")
oiseaux.env2.scl   <- as.data.frame(scale(oiseaux.env2))

## 2.
rda.oiseaux <- rda(oiseaux.sp2.hel ~ ., data = oiseaux.env2.scl)
rda.oiseaux
# Petite inertie totale (0.83488) et 9.31% expliqué
summary(rda.oiseaux)

# Colinéarité entre variables explicatives (VIF > 10 = problème)
vif.cca(rda.oiseaux)
# Ici on supprime donc élévation qui a une valeur de 9.

rda.oiseauxV2 <- rda(oiseaux.sp2.hel ~ SimpsonHabitat + temperature + precipitation, data = oiseaux.env2.scl)
rda.oiseauxV2
# Petite inertie totale (0.83488) et 8.47% expliqué
summary(rda.oiseauxV2)

# Part de variance expliquée (R² ajusté = la valeur à rapporter)
RsquareAdj(rda.oiseauxV2)
# R carré adj est de 0.08350893, cela reste une bonne part expliqué

# Tests par permutation
anova(rda.oiseauxV2, permutations = 999)                 # modèle global
# La rda explique de manière significative les 8.47 % de l'inertie contrainte
# Df Variance        F Pr(>F)    
# RDA1        1  0.05926 179.0520  0.001 ***
# RDA2        1  0.01000  30.2152  0.001 ***
# RDA3        1  0.00146   4.4148  0.001 ***
# Residual 2309  0.76417   
anova(rda.oiseauxV2, by = "axis",   permutations = 999)  # axes canoniques

# On garde les 3 premières composantes

anova(rda.oiseauxV2, by = "margin", permutations = 999)  # chaque variable
# Df Variance       F Pr(>F)    
# SimpsonHabitat    1  0.01498  45.255  0.001 ***
# temperature       1  0.04463 134.840  0.001 ***
# precipitation     1  0.00442  13.354  0.001 ***
# Residual       2309  0.76417             
# Toutes les variables sont significatives, la température semble expliqué la
# majeure partie

## 3.
ev.oiseaux <- round(100 * rda.oiseauxV2$CCA$eig / rda.oiseauxV2$tot.chi, 1)

plot(rda.oiseauxV2, scaling = 2, type = "n",
     xlab = paste0("RDA1 (", ev.oiseaux[1], " %)"),
     ylab = paste0("RDA2 (", ev.oiseaux[2], " %)"),
     main = "RDA - oiseaux (Hellinger, scaling 2)")
points(rda.oiseauxV2, display = "sites", scaling = 2, pch = 19, col = "grey50")
text(rda.oiseauxV2,   display = "species", scaling = 2, col = "darkred", cex = 0.7)
text(rda.oiseauxV2,   display = "bp",      scaling = 2, col = "navy",    cex = 0.9)

# Version plus lisible : n'afficher que les espèces les mieux ajustées
gof <- goodness(rda.oiseauxV2, choices = 1:2, display = "species")[, 2]
top <- names(sort(gof, decreasing = TRUE))[1:12]
sp  <- scores(rda.oiseauxV2, display = "species", scaling = 2)[top, ]
plot(rda.oiseauxV2, scaling = 2, display = c("sites", "bp"),
     main = "RDA - 12 espèces les mieux expliquées")
text(sp[, 1], sp[, 2], labels = rownames(sp), col = "darkred", cex = 0.75)
