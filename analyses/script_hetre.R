###########  Niche environnementale pour les espèces végétales de N.-Aq.  ###########
#####################################################################################

######## Charger les packages : #######
pacman::p_load(sf,raster,shape,dplyr,stringr,nortest) #,rgdal

# Définir dossier de travail
chemin <- file.path("data_hetre", "samples_hetre.csv")
data <- read.csv(here::here(chemin))
View(data)


#### Générer les shapefiles de espèces à partir des "samples.csv"
samples<-read.csv("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/samples_hetre.csv", header=T) # charger les points XY de l'espèce depuis le fichier "samples.csv"
d<-samples %>% distinct(species) # dataframe avec suppression des doublons pour les espèces
listD<-d$species # liste des espèces depuis le fichier "samples.csv"
dir.create("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/shp_esp", recursive = TRUE)
setwd("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/shp_esp") # Définir dossier de stockage des shapefiles des espèces

for (i in 1:length(listD)){
s <- samples %>% filter(species == listD[i]) # sélectionne les lignes correspondant à l'espèce dans le dataframe
coords <- data.frame(x = s$dd.long, y = s$dd.lat) # set the coordinates
map<-st_as_sf(s, coords = c("dd.long", "dd.lat"), crs = 2154)
st_write(map, paste("points_",listD[i],".shp", sep = ""), driver="ESRI Shapefile")
}


### Générer un tableau noms_espèces et cd_ref
Convert <- read.csv2("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/cdref_vers_latin_tot.csv")
head(Convert)
df_noms <- character()
for (i in 1:length(listD)){
nom_esp = Convert$species[Convert$cd_ref == listD[i]]
df_noms<-cbind(df_noms,nom_esp)
}
noms<-as.data.frame(t(df_noms))
noms$V1
df_noms_ref<-cbind(data.frame(as.character(noms$V1)),data.frame(as.numeric(listD)))
names(df_noms_ref)<-c("nom_latin","cd_ref_v13")
write.csv2(df_noms_ref, file=paste("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/nom_ref.csv", sep = ""))


#### Récupérer les valeurs des variables enviro pour chacune des espèces
list_r <- list.files("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/hotspots_SDC_53vars", full.names = T, pattern="asc") # Importer les rasters de variables enviro
stack_r <- stack(list_r) # compiler les rasters de variables enviro

# Extraire les valeurs des variables enviro associées aux points XY de chacune des espèces et les enregistrer en csv (!!!tps de calcul et d'écriture!!!)
dir.create("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/vars_env_esp", recursive = TRUE)
for (i in 1:length(listD)){
shp <- st_read(paste("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/shp_esp/points_",listD[i],".shp", sep = ""))
extract_r <- extract(stack_r, shp)
write.csv2(extract_r, file=paste("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/vars_env_esp/vars_env_",listD[i],".csv", sep = ""))
}



### Charger les valeurs associées à chacun des points XY de l'espèce pour les variables enviro
dir.create("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/ind_vars_env_esp", recursive = TRUE)
for (j in 1:length(listD)){
vars_env<-read.csv2(paste("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/vars_env_esp/vars_env_",listD[j],".csv", sep = ""), header=T)
v<-vars_env[-c(1)] # supprimer la 1ère colonne inutile avec les id


### Valeurs des indices de toutes les variables pour une espèce ###
# Créer les listes
mode_value <- character()
# pvalue_and <- character()
# pvalue_shap <- character()
mediane <- character()
moyenne <- character()
perc5 <- character()
perc95 <- character()
amplAv <- character()
amplTot <- character()

	# Boucle pour remplir les listes avec les valeurs d'indices
	for (i in colnames(v)) {
		y<-subset(v,select=i)
		z<-y[!is.na(y)]
		# print(colnames(y))
		
		
	#### histogramme des valeurs de présence de l'espèce pour la variable env
	# hist(z,breaks =100)
	# , xlab=colnames(z)
	# xlim=c(12.5,14.5)

	#### mode de la kernel density
	# plot.new() # nouvelle fenêtre graphique (si pas déjà ouverte pour un autre, ex: hist+lines)
	density_estimate <- density(z,na.rm=TRUE) # récupérer les valeurs de la fonction densité
	# lines(density_estimate, lwd=2)

	mode_val <- density_estimate$x[which.max(density_estimate$y)] # récupérer le mode de la densité
	# print(paste("mode =",mode_val)) # valeur du mode
	# abline(v=mode_val, col="red", lwd=2) # ajouter une ligne verticale sur le graphe à la valeur du mode
	mode_value <- c(mode_value, mode_val)

	   #### test de normalité des valeurs de présence de l'espèce pour la variable env
	# pval_and<-ad.test(z)$p.value
	# pval_shap<-shapiro.test(z)$p.value
	# print(paste("pval_shap =",pval_shap))
	# p-value<<<0.05 donc significative cad que la distribution de l'echantillon differe significativement de la loi normale
	# -> echantillon ne suit donc pas une loi normale -> utiliser la médiane ou le mode (et pas la moyenne)
	# pvalue_and <- c(pvalue_and, pval_and)
	# pvalue_shap <- c(pvalue_shap, pval_shap)

	#### médiane
	med<-median(z,na.rm=TRUE)
	# print(paste("med =",med))
	# abline(v=med, col="black", lwd=2) # ajouter une ligne verticale sur le graphe à la valeur du mode
	mediane <- c(mediane, med)

	#### moyenne
	moy<-mean(z,na.rm=TRUE)
	# print(paste("moy =",moy))
	# abline(v=moy, col="grey", lwd=2) # ajouter une ligne verticale sur le graphe à la valeur du mode
	moyenne <- c(moyenne, moy)

	#### percentiles (données avérées)
	perc<-unname(quantile(z, probs = seq(0, 1, 1/100),na.rm=TRUE))   # Percentiles
	p5<-perc[6] # valeur à 5%
	perc5 <- c(perc5, p5)
	p95<-perc[96] # valeur à 95%
	perc95 <- c(perc95, p95)
	# abline(v=perc[6], col="green", lwd=2) # ajouter une ligne verticale sur le graphe à la valeur 5%
	# abline(v=perc[96], col="green", lwd=2) # ajouter une ligne verticale sur le graphe à la valeur 95%

	#### amplitude à 95% sur la variable (données avérées)
	amplA<-perc[96]-perc[6]
	# print(paste("amplA =",amplA))
	amplAv <- c(amplAv, amplA)


	#### modèle linéaire et intervalle à 95% (
	PI<-predict(lm(z ~ 1), interval="predict")
	# abline(v=PI[1,2], col="blue", lwd=2) # ajouter une ligne verticale sur le graphe à la valeur lwr
	# abline(v=PI[1,3], col="blue", lwd=2) # ajouter une ligne verticale sur le graphe à la valeur upr
	amplT<-PI[1,3]-PI[1,2]
	amplTot <- c(amplTot, amplT)
	# print(paste("amplT =",amplT))

		# dev.new()
		# varEsp(z)
	}

# Regrouper les listes dans un dataframe des valeurs d'indices
df_vals<-cbind(data.frame(as.numeric(mode_value)), data.frame(as.numeric(mediane)), data.frame(as.numeric(moyenne)), data.frame(as.numeric(perc5)), data.frame(as.numeric(perc95)), data.frame(as.numeric(amplAv)), data.frame(as.numeric(amplTot)))
names(df_vals)<-c("mode_value","mediane","moyenne","perc5","perc95","amplAv","amplTot")
rownames(df_vals)<-c(colnames(v))
# head(df_vals)

# Enregistrer le dataframe des valeurs d'indices
write.csv2(df_vals, file=paste("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/ind_vars_env_esp/indices_varsEnv_",listD[j],".csv", sep = ""))
}


# Définir dossier de travail
dir.create("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/hist_vars_env", recursive = TRUE)
setwd("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/hist_vars_env")

### Histogrammes pour toutes les variables pour chaque espèce ###
for (j in 1:length(listD)){
vars_env<-read.csv2(paste("C:/CBNSA/Y_formations/Formation_CESAB_2026/projet_JDD_RD/vars_env_esp/vars_env_",listD[j],".csv", sep = ""), header=T)
v<-vars_env[-c(1)] # supprimer la 1ère colonne inutile avec les id


	pdf(paste("hist_varsEnv_",listD[j],".pdf", sep = ""))
	for (i in colnames(v)) {
		y<-subset(v,select=i)
		z<-y[!is.na(y)]
		
	#### histogramme des valeurs de présence de l'espèce pour la variable env
	hist(z,breaks =100,
		xlab=colnames(y),
		main = paste("taxrefV13_",listD[j], sep = ""), # cdref espèce
		cex.main = 1.2 # titre de la carte avec le nom latin de l'espece qui correspond au cdref
		)

	#### mode de la kernel density
	# plot.new() # nouvelle fenêtre graphique (si pas déjà ouverte pour un autre, ex: hist+lines)
	density_estimate <- density(z,na.rm=TRUE) # récupérer les valeurs de la fonction densité
	lines(density_estimate, lwd=2)

	mode_val <- density_estimate$x[which.max(density_estimate$y)] # récupérer le mode de la densité
	# print(paste("mode =",mode_val)) # valeur du mode
	abline(v=mode_val, col="black", lwd=2) # ajouter une ligne verticale sur le graphe à la valeur du mode
	# mode_value <- c(mode_value, mode_val)

	   #### test de normalité des valeurs de présence de l'espèce pour la variable env
	# pval_shap<-shapiro.test(z)$p.value
	# print(paste("pval_shap =",pval_shap))
	# p-value<<<0.05 donc significative cad que la distribution de l'echantillon differe significativement de la loi normale
	# -> echantillon ne suit donc pas une loi normale -> utiliser la médiane ou le mode (et pas la moyenne)
	# pvalue_shap <- c(pvalue_shap, pval_shap)

	#### médiane
	med<-median(z,na.rm=TRUE)
	# print(paste("med =",med))
	abline(v=med, col="red", lwd=2) # ajouter une ligne verticale sur le graphe à la valeur du mode
	# mediane <- c(mediane, med)

	#### moyenne
	moy<-mean(z,na.rm=TRUE)
	# print(paste("moy =",moy))
	abline(v=moy, col="blue", lwd=2) # ajouter une ligne verticale sur le graphe à la valeur du mode
	# moyenne <- c(moyenne, moy)

	#### percentiles (données avérées)
	perc<-unname(quantile(z, probs = seq(0, 1, 1/100),na.rm=TRUE))   # Percentiles
	p5<-perc[6] # valeur à 5%
	# perc5 <- c(perc5, p5)
	p95<-perc[96] # valeur à 95%
	# perc95 <- c(perc95, p95)

	abline(v=perc[6], col="green", lwd=2, lty=2) # ajouter une ligne verticale sur le graphe à la valeur 5%
	abline(v=perc[96], col="green", lwd=2, lty=2) # ajouter une ligne verticale sur le graphe à la valeur 95%

	#### modèle linéaire et intervalle à 95% (
	PI<-predict(lm(z ~ 1), interval="predict")
	abline(v=PI[1,2], col="orange", lwd=2, lty=2) # ajouter une ligne verticale sur le graphe à la valeur lwr
	abline(v=PI[1,3], col="orange", lwd=2, lty=2) # ajouter une ligne verticale sur le graphe à la valeur upr
	amplT<-PI[1,3]-PI[1,2]
	# amplTot <- c(amplTot, amplT)
	# print(paste("amplT =",amplT))


	}
  dev.off()
}
