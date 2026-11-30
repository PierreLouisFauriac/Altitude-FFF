############################################################################# 
# HAB933B : Exploration avancées des données multidimensionnelles (EXADIM)  # 
#                               Script complet                              #
#         Pierre-Louis Fauriac, Pierre Frénois, Maxence Fouillade           #
#                               Novembre 2026                               #
#############################################################################

########## Packages utilisés ################################################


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


######### Analyses multivariées #############################################
