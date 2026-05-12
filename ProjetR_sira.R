#répertoire de travail
setwd("C:/Users/Sira Dia/OneDrive/Desktop/Projet_fin_annee")
getwd()


#Installation des packages nécessaires
install.packages("dplyr") 
install.packages("writexl")

# Chargement des packages
library(dplyr) # pour manipuler des tableaux (tibbles, data frames)
library(writexl) # pour exporter la base au format Excel

set.seed(42) # permet de reproduire la même simulation à chaque fois
n = 100  # nombre de ménages simulés 

# Création de la base de données
base_dakar = tibble(
  nb_personnes = sample(2:8, n, replace = TRUE),
  taille_maison = nb_personnes * sample(10:18, n, replace = TRUE),  # m²
  nb_appareils = nb_personnes + sample(0:2, n, replace = TRUE),     # dépend de nb_personnes
  puissance_total_kW = round(nb_appareils * runif(n, 0.3, 0.9), 2), # entre 300W et 900W par appareil
  duree_util_jour = round(runif(n, 3, 8), 1),                       # durée quotidienne d'utilisation (h)
  max_kwh_jour = round(puissance_total_kW * duree_util_jour * runif(n, 0.7, 1), 1), # consommation max/jour
  kwh_semaine = round(max_kwh_jour * 7 * runif(n, 0.7, 0.95), 1)    # consommation hebdomadaire
)

# Fonction des tarifs Woyofal
tarif_woyofal = function(kwh) {
  if (kwh <= 150) {
    tarif = 91.17
  } else if (kwh <= 250) {
    tarif = 136.49
  } else {
    tarif = 149.06
  }
  return(round(kwh * tarif))
}

base_dakar$kwh_mensuel = round(base_dakar$kwh_semaine * 4.33)
base_dakar$recharge_fcfa_mensuel = round(sapply(base_dakar$kwh_mensuel, tarif_woyofal))
base_dakar$recharge_fcfa_hebdo = round (base_dakar$recharge_fcfa_mensuel / 4.33)
       


#Application du tarif pour calculer le montant rechargé
base_dakar$recharge_fcfa = round(sapply(base_dakar$kwh_semaine, tarif_woyofal))

#Ajout de la tranche Woyofal
base_dakar$tranche_woyofal = case_when(
  base_dakar$kwh_semaine <= 150 ~ "Tranche 1",
  base_dakar$kwh_semaine <= 250 ~ "Tranche 2",
  TRUE ~ "Tranche 3"
)

#Calcul du revenu mensuel
base_dakar$revenu_mensuel = round(
  100000 +
    base_dakar$puissance_total_kW * 30000 +
    base_dakar$taille_maison * 80 +
    rnorm(n, mean = 0, sd = 15000)
)

# Export en Excel
write_xlsx(base_dakar, "base_dakar_woyofal.xlsx")



#Renomme la base de donnée
data = base_dakar

data = subset(data, select = -c(tranche_woyofal, kwh_mensuel, recharge_fcfa_mensuel, recharge_fcfa_hebdo))

#Aperçu de la base de donnée
View(data)
head(data)


#analyse descriptive
install.packages("psych")
library(psych)

#Apercu
describe(data)
summary(data)




#voir la linéarité entre les variables
pairs(data)



#visualisation : histogramme
par(mfrow = c(2,2))
hist(data$nb_personnes , main="Histogramme du nombre de personnes/maison", xlab="Nb_personnes", col="gray", proba =T, nclass = 50)
lines(density(data$nb_personnes))

hist(data$taille_maison, main="Histogramme de la taille de chaque maison", xlab="Taille_maison",  col="lightblue",proba =T, nclass = 50)
lines(density(data$taille_maison))

hist(data$puissance_total_kW, main="Histogramme de la puissance totale des appareils", xlab="Puissance_total", col="lightgreen", proba =T, nclass = 50)
lines(density(data$puissance_total_kW))

hist(data$nb_appareils, main="Histogramme du nombre d'appareils électriques", xlab="Nb_appareils", col="red", proba =T, nclass = 50)
lines(density(data$nb_appareils))

hist(data$duree_util_jour, main="Histogramme de la durée moyenne d'utilisation" , xlab="Duree_moyenne_utilisation_jour_h", col="pink", proba =T, nclass = 50)
lines(density(data$duree_util_jour))

hist(data$max_kwh_jour, main="Histogramme du nombre max de kWh par jour" , xlab="max_kwh_jour", col="brown", proba =T, nclass = 50)
lines(density(data$max_kwh_jour))

hist(data$revenu_mensuel, main="Histogramme du revenu mensuel de chaque ménage" , xlab="Revenu_mensuel", col="blue", proba =T, nclass = 50)
lines(density(data$revenu_mensuel))

hist(data$recharge_fcfa, main="Histogramme du montant de recharge d'électricité " , xlab="Recharge_fcfa", col="yellow", proba =T, nclass = 50)
lines(density(data$recharge_fcfa))

hist(data$kwh_semaine, main="Histogramme de la consommation total d'électricité/semaine" , xlab="kwh_semaine", col="brown", proba =T, nclass = 50)
lines(density(data$kwh_semaine))

# Voir la linéarité entre les deux variables explicatives
par(mfrow=c(1,5))
plot(x=data$duree_util_jour, y=data$kwh_semaine, main = "kwh_semaine~duree_util_jour")
abline(lm(data$kwh_semaine~data$duree_util_jour), col=1)

plot(x=data$recharge_fcfa, y=data$kwh_semaine, main = "kwh_semaine~recharge_fcfa")
abline(lm(data$kwh_semaine~data$recharge_fcfa), col=1)

plot(x=data$max_kwh_jour, y=data$kwh_semaine, main = "kwh_semaine~max_kwh_jour")
abline(lm(data$kwh_semaine~data$max_kwh_jour), col=1)

plot(x=data$nb_personnes, y=data$kwh_semaine, main = "kwh_semaine~nb_personnes")
abline(lm(data$kwh_semaine~data$nb_personnes), col=1)

plot(x=data$taille_maison, y=data$kwh_semaine, main = "kwh_semaine~taille_maison")
abline(lm(data$kwh_semaine~data$taille_maison), col=1)

plot(x=data$revenu_mensuel, y=data$kwh_semaine, main = "kwh_semaine~revenu_mensuel")
abline(lm(data$kwh_semaine~data$revenu_mensuel), col=1)

plot(x=data$nb_appareils, y=data$kwh_semaine, main = "kwh_semaine~nb_appareils")
abline(lm(data$kwh_semaine~data$nb_appareils), col=1)

plot(x=data$puissance_total_kW, y=data$kwh_semaine, main = "kwh_semaine~puissance_total_kwh")
abline(lm(data$kwh_semaine~data$puissance_total_kW), col=1)


#corrélation
cor(data$nb_appareils, data$kwh_semaine)
cor(data$nb_personnes, data$kwh_semaine)
cor(data$taille_maison, data$kwh_semaine)
cor(data$recharge_fcfa, data$kwh_semaine)
cor(data$nb_appareils, data$kwh_semaine)
cor(data$max_kwh_jour, data$kwh_semaine)
cor(data$puissance_total_kW, data$kwh_semaine)
cor(data$revenu_mensuel, data$kwh_semaine)


#autre alternative avec la table de corrélation complète
cor_matrix = cor(data)
cor_matrix


#boxplot
par(mfrow=c(1,5))
boxplot(data$nb_personnes,main="nb_personnes")
boxplot(data$nb_appareils, main="nb_appareils")
boxplot(data$taille_maison, main="taille_maison")
boxplot(data$recharge_fcfa, main="recharge_fcfa")
boxplot(data$puissance_total_kW, main="puissance_total_kwh")
boxplot(data$max_kwh_jour, main="max_kwh_jour")
boxplot(data$duree_util_jour, main="duree_util_jour")
boxplot(data$revenu_mensuel, main="revenu_mensuel")


#visualisation avec ggplot2
install.packages("ggplot2")
library(ggplot2)

ggplot(data, aes(x=nb_personnes, y=kwh_semaine)) +
  geom_point(color="blue") + geom_smooth(method="lm", col="red") +
  labs(title="Relation entre le nombre de personnes et la consommation hebdomadaire", x="Nb_personnes", y="Kwh_semaine")

ggplot(data, aes(x=taille_maison, y=kwh_semaine)) +
  geom_point(color="blue") + geom_smooth(method="lm", col="red") +
  labs(title="Relation entre la taille des maisons et la consommation hebdomadaire", x="Taille_maison", y="Kwh_semaine")

ggplot(data, aes(x=nb_appareils, y=kwh_semaine)) +
  geom_point(color="blue") + geom_smooth(method="lm", col="red") +
  labs(title="Relation entre le nombre d'appareils et la consommation hebdomadaire", x="Nb_appareils ", y="Kwh_semaine")

ggplot(data, aes(x=puissance_total_kW, y=kwh_semaine)) +
  geom_point(color="blue") + geom_smooth(method="lm", col="red") +
  labs(title="Relation entre la puissance total des appareils et la consommation hebdomadaire", x="Puissance_total_kwh", y="Kwh_semaine")

ggplot(data, aes(x=duree_util_jour, y=kwh_semaine)) +
  geom_point(color="blue") + geom_smooth(method="lm", col="red") +
  labs(title="Relation entre la durée quotidienne d'utilisation et la consommaton hebdomadaire", x="Duree_util_jour", y="Kwh_semaine")


ggplot(data, aes(x=max_kwh_jour, y=kwh_semaine)) +
  geom_point(color="blue") + geom_smooth(method="lm", col="red") +
  labs(title="Relation entre la consommation maximale/jour et la consommaton hebdomadaire", x="max_kwh_jour", y="Kwh_semaine")


ggplot(data, aes(x=recharge_fcfa, y=kwh_semaine)) +
  geom_point(color="blue") + geom_smooth(method="lm", col="red") +
  labs(title="Relation entre le montant total rechargé par semaine et la consommaton hebdomadaire", x="Recharge_fcfa", y="Kwh_semaine")


ggplot(data, aes(x=revenu_mensuel, y=kwh_semaine)) +
  geom_point(color="blue") + geom_smooth(method="lm", col="red") +
  labs(title="Relation entre le revenu mensuel de chaque ménage et la consommaton hebdomadaire", x="Revenu_mensuel", y="Kwh_semaine")



#divise notre base
set.seed(101) #pour avoir les memes individus
sample=sample.int(n=nrow(data), size= floor(.80*nrow(data)), replace=F) 
train=data[sample,]
test=data[-sample,]


#estimation de modèle simple
model1=lm(kwh_semaine~nb_personnes, data=train) 
summary(model1)

model2 = lm(kwh_semaine ~ recharge_fcfa, data=train)
summary(model2)

model3 = lm(kwh_semaine ~ nb_appareils, data=train)
summary(model3)

model4 = lm(kwh_semaine ~ revenu_mensuel, data=train)
summary(model4)

model5 = lm(kwh_semaine ~ duree_util_jour, data=train)
summary(model5)

model6 = lm(kwh_semaine ~ max_kwh_jour, data=train)
summary(model6)

model7 = lm(kwh_semaine ~ taille_maison, data=train)
summary(model7)

model8 = lm(kwh_semaine ~ puissance_total_kW, data=train)
summary(model8)


#régression linéaire multiple
model_final = lm(kwh_semaine ~ nb_appareils  + duree_util_jour + recharge_fcfa + max_kwh_jour  + nb_personnes + taille_maison + puissance_total_kW + revenu_mensuel, data=train)
summary(model_final)


install.packages("car")
library(car)
vif(model_final)  # VIF > 5 ou 10 = multicolinéarité possible

#pour avoir le meilleur modèle
library(MASS)
model_all = lm(kwh_semaine ~ ., data = train)
best_model = stepAIC(model_all, direction = "both")
summary(best_model)


#test de la normalité des résidus
shapiro.test(residuals(best_model))



#petite démonstration de la variance des résidus
# Extraire les résidus
residus = residuals(best_model)

# Histogramme avec densité
par(mfrow = c(1,1))
hist(residus, 
     breaks = 15, 
     col = "lightblue", 
     main = "Distribution des résidus du modèle",
     xlab = "Résidus", 
     probability = TRUE)

# Ajouter la courbe de densité
lines(density(residus), col = "darkblue", lwd = 2)




install.packages("lmtest")
library(lmtest)

#fiabilité du model
bptest(best_model) #hétéroscédasticité
dwtest(best_model)


# Charger les bons packages
install.packages("sandwich")
library(sandwich)

# Appliquer une variance-covariance robuste 
vcov_robust = vcovHC(best_model, type = "HC1")

# Recalculer les tests des coefficients avec cette matrice robuste
coeftest(best_model, vcov = vcov_robust)



# Définir le seuil
seuil = mean(data$kwh_semaine) + 1.5 * sd(data$kwh_semaine)

# Créer une variable binaire
data$surconsommation = ifelse(data$kwh_semaine > seuil, 1, 0)

#comparaison des groupes (surconsommateurs ou non)
aggregate(. ~ surconsommation, data = data[, c("surconsommation", "nb_personnes", "nb_appareils", "puissance_total_kW", "recharge_fcfa", "revenu_mensuel", "kwh_semaine", "duree_util_jour")], mean)

boxplot(kwh_semaine ~ surconsommation, data = data, 
        main = "Comparaison consommation hebdomadaire", 
        xlab = "Surconsommation (0 = non, 1 = oui)", 
        ylab = "kWh/semaine", col = c("lightgreen", "orange"))


# Test de Student pour la consommation hebdomadaire selon le groupe
t_test_result <- t.test(kwh_semaine ~ surconsommation, data = data)

# Afficher le résultat
print(t_test_result)






