########## Packages utilisés ################################################


########## Données ##########################################################

### import des trois jeux de données
#NOTA : Déposer fichiers CSV dans sous-repertoire de travail nommé "donnees"

bourdons <- read.csv("./donnees/bourdons.csv")
criquets <- read.csv("./donnees/criquets.csv")
oiseaux <- read.csv("./donnees/oiseaux.csv")

### Création des tableaux

# Nombre de sites (lignes) et nombre d'espèces + variables enviro (colonnes) 
dim(bourdons)
dim(criquets)
dim(oiseaux)

# noms de colonnes
names(bourdons)
names(criquets)
names(oiseaux)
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



