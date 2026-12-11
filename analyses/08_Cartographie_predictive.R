library(ranger)

# Chargement du modèle
rf_final <- readRDS("outputs/06_RF_final_projection.rds")

# Chargement et préparation de la grille
grille <- sf::st_read("outputs/07_grille_pred_PNMCCA.gpkg")

# Transformation du champ surfstat en facteurs
codes_surfstat_2023 <- c("Association a rhodolithes",
                         "Association de la matte morte de Posidonia oceanica",
                         "Biocenose Coralligene",
                         "Biocenose de l herbier a Posidonia oceanica",
                         "Biocenose de la roche du large",
                         "Biocenose des algues infralittorales",
                         "Biocenose des galets infralittoraux",
                         "Fonds meubles circalittoraux",
                         "Fonds meubles infralittoraux",
                         "Habitats artificiels",
                         "Herbiers a Cymodocees",
                         "Zone bathyale",
                         "Herbier mixte a Zostera noltii",
                         "Herbiers a Zostera noltei")

names(codes_surfstat_2023) <- c(1:14)
grille$surfstat_str <- codes_surfstat_2023[grille$surfstat]
grille$surfstat <- grille$surfstat_str
grille$surfstat_str <- NULL

# Transformation en facteur
grille$surfstat <- as.factor(grille$surfstat)

# Conservation que des habitats potentiels (sinon on produit de la rhodolithe n'importe où jusqu'à la côte)
grille <- grille[grille$surfstat %in% c("Association a rhodolithes",
                                        "Association de la matte morte de Posidonia oceanica",
                                        "Biocenose de l herbier a Posidonia oceanica",
                                        "Biocenose des algues infralittorales",
                                        "Biocenose Coralligene",
                                        "Fonds meubles circalittoraux",
                                        "Fonds meubles infralittoraux"),]

# Pour info le détail des occurrences de rhodolithe par habitat dans le jeu de données complet
# Fonds meubles circalittoraux : 720 271
# Fonds meubles infralittoraux : 19 197
# Biocenose Coralligene : 7799
# Association de la matte morte de Posidonia oceanica : 3172
# Biocenose de l herbier a Posidonia oceanica : 2407
# Biocenose des algues infralittorales : 1166

# On supprime les points dans un range bathy inexploré et improbable pour la présence de rhodolithes
grille <- grille[grille$profondeur < -30,]
grille <- grille[grille$profondeur > -120,]

# grille <- grille[sample(1:nrow(grille), 100000, replace = FALSE),]
grille_df <- as.data.frame(grille)


# Prédiction
pr <- predict(rf_final, data = grille_df)$predictions

classes <- colnames(pr)
pred_label <- factor(
  colnames(pr)[max.col(as.matrix(pr))],
  levels = classes
)

# On ajoute la colonne prédite au gpkg
grille$cd_hab <- pred_label
grille <- grille[, c("cd_hab","geom")]

# Export des résultats
#sf::st_write(grille, "outputs/08_cartographie_predictive_tous_habitats.gpkg", append = FALSE)

# Conversion en raster
df <- cbind(sf::st_coordinates(grille), sf::st_drop_geometry(grille)[, "cd_hab"])
r <- terra::rast(df, type = "xyz", crs = sf::st_crs(grille)$wkt)
names(r) <- "cd_hab"

terra::writeRaster(x = r, 
                   filename = "outputs/08_cartographie_predictive_tous_habitats.tif", 
                   overwrite = TRUE,
                   datatype  = "FLT4S",
                   gdal = c("COMPRESS=DEFLATE", "TILED=YES")
)

###################################
### FUSION AVEC DONNEES TERRAIN ###
###################################

# Lecture données terrain
dsn = "\\\\192.168.1.210/Andromede/CartoNAS/ETUDES/CAREMaerl_CARHO_2024/SIG/CARHO/CARHO_010926/Projet QGIS/DATA TRAITEES/BIOCENOSES/eco_biocenoses_2025_PNMCCA_Carho_pol_L93.shp"

verite <- sf::st_read(dsn)
extrapol <- verite[verite$extrapol %in% c("Rhodolithes", "Fonds meubles"),]
verite <- verite[verite$extrapol == "Non",]

# Transformation noms cod_mnhn en cd_hab factoriel
verite <- verite[,c("cod_mnhn","biocenose","geometry")]
verite$cod_mnhn[which(verite$biocenose == "Boxworks")] <- "IV.2.2.b.B"

verite$cod_mnhn[verite$cod_mnhn == "III.2.2."] <- "8" # "III.2.2. SFBC"
verite$cod_mnhn[verite$cod_mnhn == "III.3.2."] <- "1" # IV.2.2. DC
verite$cod_mnhn[verite$cod_mnhn == "III.3.2.a."] <- "2" # IV.2.2.a. Maërl DC
verite$cod_mnhn[verite$cod_mnhn == "III.3.2.b.P"] <- "4" # IV.2.2.b. Pralines DC"
verite$cod_mnhn[verite$cod_mnhn == "IV.2.2."] <- "1" # "IV.2.2. DC"
verite$cod_mnhn[verite$cod_mnhn == "IV.2.2.a."] <- "2" # "IV.2.2.a. Maërl DC"
verite$cod_mnhn[verite$cod_mnhn == "IV.2.2.b."] <- "4" # "IV.2.2.b. Pralines DC"
verite$cod_mnhn[verite$cod_mnhn == "IV.2.2.b.P"] <- "4" # "IV.2.2.b. Pralines DC"
verite$cod_mnhn[verite$cod_mnhn == "IV.2.2.b.B"] <- "3" # "IV.2.2.b. Boxworks DC"
verite$cod_mnhn[verite$cod_mnhn == "IV.2.2.c."] <- "5" # "IV.2.2.c. Peyssonnelia libres"
verite$cod_mnhn[verite$cod_mnhn == "IV.2.3.b."] <- "6" # "IV.2.3.b. Faciès à L. phalangium"
verite$cod_mnhn[verite$cod_mnhn == "IV.2.4."] <- "7" # "IV.2.4. SGCF - circalittoral"
verite$cod_mnhn[verite$cod_mnhn == "asso rhodo indé IV.2.2."] <- "9" # "IV.2.4. SGCF - circalittoral"
verite$cod_mnhn[verite$cod_mnhn == "asso rhodo indé IV.2.4."] <- "10" # "IV.2.4. SGCF - circalittoral"

verite$biocenose <- NULL
colnames(verite)[1] <- "cd_hab"
verite$cd_hab <- as.numeric(verite$cd_hab)

# Classes avec classes additionnelles dasn l'ordre pour la suite avec les surfaces et calcul de stockage carbone
classes <- c(classes, 
             "IV.2.3.b. Faciès à L. phalangium",
             "IV.2.4. SGCF - circalittoral",
             "III.2.2. SFBC",
             "asso rhodo indé IV.2.2.",
             "asso rhodo indé IV.2.4.")

# Transormation en raster
r_verite <- terra::rasterize(x = verite, y = r, "cd_hab")
names(r) <- "cd_hab"

# On remplace les valeurs manquantes du raster verite par celui issu du modele
terra::values(r_verite)[is.na(terra::values(r_verite))] <- terra::values(r)[is.na(terra::values(r_verite))]

terra::writeRaster(x = r_verite, 
                   filename = "outputs/08_cartographie_combinee_verite_predictif.tif", 
                   overwrite = TRUE,
                   datatype  = "FLT4S",
                   gdal = c("COMPRESS=DEFLATE", "TILED=YES")
)

### CALCUL SURFACES PAR HABITAT DANS LE PARC
areas <- table(terra::values(r_verite)) * terra::res(r_verite)^2 / 10000
stats <- data.frame("cd_hab" = classes[as.numeric(names(areas))],
                    "area" = as.vector(areas))
stats$Carbone_T_an_bas <- stats$area * 10000 * 0.210 / 1000 # surface en m² x prod basse en kg / m² puis / 1000 pour avoir en tonnes
stats$Carbone_T_an_haute <- stats$area * 10000 * 0.289 / 1000 # surface en m² x prod basse en kg / m² puis / 1000 pour avoir en tonnes

write.table(stats, "outputs/08_Surfaces_production_carbone.csv", sep = ";", dec = ".", row.names = FALSE)


####################################################
### CARTE DISCORDANCE PREDICTIONS EXTRAPOLATIONS ###
####################################################

# Transormation extrapolation en raster
extrapol$extrapol[extrapol$extrapol == "Rhodolithes"] <- 1
extrapol$extrapol[extrapol$extrapol == "Fonds meubles"] <- 0
extrapol$extrapol <- as.numeric(extrapol$extrapol)

r_extrapol <- terra::rasterize(x = extrapol, y = r, "extrapol")
names(r_extrapol) <- "extrapol"

# Transformation raster prediction en 0 et 1
r_verite[terra::values(r_verite) %in% c(1, 6, 7, 8)] <- 0
r_verite[terra::values(r_verite) %in% c(2, 3, 4, 5, 9, 10)] <- 1

terra::writeRaster(x = r_verite, 
                   filename = "outputs/08_cartographie_predictive_rhodolithes_binaire.tif", 
                   overwrite = TRUE,
                   datatype  = "FLT4S",
                   gdal = c("COMPRESS=DEFLATE", "TILED=YES")
)

# Définition des discordances
discordances <- r_verite
#discordances[r_verite == 0 & r_extrapol == 0] <- 2
discordances[r_verite == 1 & r_extrapol == 1] <- 2
discordances[r_verite == 1 & r_extrapol == 0] <- 3
discordances[r_verite == 0 & r_extrapol == 1] <- 4

# 1 = gris = rhodolithes prédites mais pas de donnée d'extrapol
# 2 = bleu = concordance prédiction et extrapolation de rhodolithes
# 3 = rouge = discordance prédiction et extrapolation
# 4 = rouge = discordance prédiction et extrapolation


terra::writeRaster(x = discordances, 
                   filename = "outputs/08_cartographie_discordances.tif", 
                   overwrite = TRUE,
                   datatype  = "FLT4S",
                   gdal = c("COMPRESS=DEFLATE", "TILED=YES")
)


