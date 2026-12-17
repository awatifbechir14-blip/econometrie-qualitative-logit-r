# ============================================================
# PROJET ECONOMETRIE QUALITATIVE — Partie 1 : Notation Yuka
# ============================================================


# ============================================================
# ÉTAPE 0 — CHARGEMENT ET NETTOYAGE DES DONNÉES
# ============================================================

# Nettoyer l'environnement R pour partir sur une base vide

rm(list = ls())

# --- 0.1 Chargement ---
# Le fichier utilise ; comme séparateur et . comme décimal
donnees <- read.csv("jeu_donnees_yuka.csv",
                    sep = ";",
                    stringsAsFactors = FALSE)

dim(donnees)    # 1000 12

# --- 0.2 Conversion des variables continues en numérique ---
# Elles sont lues comme texte à cause du format du fichier
# as.numeric() les convertit proprement
vars_continues <- c("calories_100g", "sucres_100g", "graisses_saturees_100g",
                    "sel_100g", "fibres_100g", "proteines_100g")

for (var in vars_continues) {
  donnees[[var]] <- as.numeric(donnees[[var]])
}

# Vérification : toutes doivent être "num" maintenant
str(donnees[, vars_continues])

# --- 0.3 Suppression des colonnes inutiles ---
donnees <- donnees[, !names(donnees) %in% c("id_produit", "classe_yuka")]
dim(donnees)    # 1000 10

# --- 0.4 Transformation en facteur ordonné ---
# IMPORTANT : dans le fichier original, score_yuka_ordonne contient
# les CHIFFRES 1/2/3/4 (pas les labels texte) — on utilise donc levels numériques
donnees$score_yuka_ordonne <- factor(
  donnees$score_yuka_ordonne,
  levels  = c(1, 2, 3, 4),
  labels  = c("Mauvais", "Mediocre", "Bon", "Excellent"),
  ordered = TRUE
)

# Vérification CRITIQUE
is.ordered(donnees$score_yuka_ordonne)  # doit être TRUE
levels(donnees$score_yuka_ordonne)      # "Mauvais" "Mediocre" "Bon" "Excellent"
table(donnees$score_yuka_ordonne)       # 368 / 269 / 230 / 133

# --- 0.5 Vérification NA ---
colSums(is.na(donnees))   # tout doit être à 0

# --- 0.6 Vérification finale ---
str(donnees)
# Attendu :
# calories_100g etc. : num 
# nb_additifs, bio, ultra_transforme : int 
# score_yuka_ordonne : Ord.factor w/ 4 levels 

summary(donnees)


# ============================================================
# ÉTAPE 1 — STATISTIQUES DESCRIPTIVES 
# ============================================================

# --- 1.0 Équilibre de l'échantillon ---
# Avant toute analyse, on verifie la distribution de la variable dépendante
# Pour savoir si l'echntillon est équilibré ou désequilibré

# Fréquences absolues : nombre de produits par classe Yuka
table(donnees$score_yuka_ordonne)
# Fréquences relatives : pourcentage de chaque classe
round(prop.table(table(donnees$score_yuka_ordonne)) * 100, 1)

# Visualisation : barplot de la distribution des 4 classes
# Les couleurs reprennent le code couleur de l'application Yuka
barplot(
  table(donnees$score_yuka_ordonne),
  main   = "Distribution des notations Yuka (n = 1000 produits)",
  xlab   = "Classe Yuka",
  ylab   = "Nombre de produits",
  col    = c("red", "orange", "lightgreen", "green"),
  border = "white",
  ylim   = c(0, 420)
)
# Ajoute des effectifs au-dessus de chaque barre
text(
  x      = c(0.7, 1.9, 3.1, 4.3),
  y      = table(donnees$score_yuka_ordonne) + 12,
  labels = paste0(table(donnees$score_yuka_ordonne),
                  " (", round(prop.table(table(donnees$score_yuka_ordonne)) * 100, 1), "%)"),
  cex    = 0.85
)


# --- 1.1 Statistiques descriptives GLOBALES ---

# Identifier les variables continues et discrete (nb additif est dicret mais les 6 autres  variables nutritionnelles sont continues)
vars_continues <- c("calories_100g", "sucres_100g", "graisses_saturees_100g",
                    "sel_100g", "fibres_100g", "proteines_100g", "nb_additifs")

# Tableau complet : min, Q1, médiane, moyenne, Q3, max
summary(donnees[, vars_continues])

# Ajout de l'écart-type
# sapply applique la fonction sd() à chaque colonne de vars_continues
ecarts_types <- sapply(donnees[, vars_continues], sd, na.rm = TRUE)
round(ecarts_types, 2)

# Tableau des variables binaires : proportion de 1 (= oui)
# bio = 1 signifie que le produit est biologique
# ultra_transforme = 1 signifie que le produit est ultra-transformé
cat("Proportion produits BIO :", round(mean(donnees$bio) * 100, 1), "%\n")
cat("Proportion produits ULTRA-TRANSFORMÉS :", round(mean(donnees$ultra_transforme) * 100, 1), "%\n")


# --- 1.2 Statistiques descriptives PAR GROUPE (par classe Yuka) ---
# Objectif : évaluer la capacité discriminante de chaque variable
# Si une variable varie fortement selon la classe alors elle sera utile dans le modèle

# Moyennes de chaque variable continue, calculées séparément pour chaque classe Yuka
# aggregate() découpe le dataset par score_yuka_ordonne et calcule la moyenne
stats_par_groupe <- aggregate(
  . ~ score_yuka_ordonne,
  data = donnees[, c("score_yuka_ordonne", vars_continues)],
  FUN  = mean
)

# Arrondir à 2 décimales pour la lisibilité
stats_par_groupe[, -1] <- round(stats_par_groupe[, -1], 2)

# Afficher le tableau 
print(stats_par_groupe)

# Même tableau mais avec les médianes (plus robuste aux valeurs extrêmes)
stats_par_groupe_med <- aggregate(
  . ~ score_yuka_ordonne,
  data = donnees[, c("score_yuka_ordonne", vars_continues)],
  FUN  = median
)
stats_par_groupe_med[, -1] <- round(stats_par_groupe_med[, -1], 2)
print(stats_par_groupe_med)

# Proportions de bio et ultra_transforme PAR GROUPE
# prop.table avec margin=2 calcule les proportions en colonne (par classe)
#--- Proportion BIO par classe Yuka ---#
round(prop.table(table(donnees$bio, donnees$score_yuka_ordonne), margin = 2) * 100, 1)

#--- Proportion ULTRA-TRANSFORMÉ par classe Yuka ---#
round(prop.table(table(donnees$ultra_transforme, donnees$score_yuka_ordonne), margin = 2) * 100, 1)


# --- 1.3 Visualisations — Boxplots par classe Yuka ---
# Un boxplot montre la distribution d'une variable pour chaque classe
# Objectif : voir visuellement si la variable discrimine bien les classes

# Organiser les graphiques en grille 2x3 (2 lignes, 3 colonnes)
par(mfrow = c(2, 3))

# Boucle sur les 6 variables nutritionnelles continues (on exclut nb_additifs traité à part)
for (var in c("calories_100g", "sucres_100g", "graisses_saturees_100g",
              "sel_100g", "fibres_100g", "proteines_100g")) {
  boxplot(
    donnees[[var]] ~ donnees$score_yuka_ordonne,
    main   = var,                                    # Titre = nom de la variable
    xlab   = "Classe Yuka",
    ylab   = "Valeur",
    col    = c("red", "orange", "lightgreen", "green"), # Couleurs Yuka
    border = "gray30",
    cex.main = 0.9                                   # Taille du titre légèrement réduite
  )
}

# graphique pour nb_additifs
par(mfrow = c(1, 1))
boxplot(
  donnees$nb_additifs ~ donnees$score_yuka_ordonne,
  main   = "Nombre d'additifs par classe Yuka (variable clé)",
  xlab   = "Classe Yuka",
  ylab   = "Nombre d'additifs",
  col    = c("red", "orange", "lightgreen", "green"),
  border = "gray30"
)

# --- 1.4 Tests du Khi-deux d'indépendance ---
# Objectif : tester si les variables qualitatives (bio, ultra_transforme)
# sont significativement associées au score Yuka
# H0 : les deux variables sont INDÉPENDANTES
# H1 : il existe une association significative
# Si p-value < 0.05 alors on rejette H0 et cela signifie que la variable est liée au score ce qui justifie son inclusion

#####TEST KHI-DEUX : bio vs score_yuka_ordonne#####

# Tableau croisé bio × score Yuka
table_bio <- table(donnees$bio, donnees$score_yuka_ordonne)
print(table_bio)
# Test du Khi-deux
test_bio <- chisq.test(table_bio)
print(test_bio)

######TEST KHI-DEUX : ultra_transforme vs score_yuka_ordonne######
# Tableau croisé ultra_transforme × score Yuka
table_ultra <- table(donnees$ultra_transforme, donnees$score_yuka_ordonne)
print(table_ultra)
# Test du Khi-deux
test_ultra <- chisq.test(table_ultra)
print(test_ultra)

# --- 1.5 Matrice de corrélation et détection de multicolinéarité ---
# Objectif : identifier les variables fortement corrélées entre elles
# Si |r| > 0.8 entre deux variables → risque de multicolinéarité dans le modèle
# → envisager de retirer l'une des deux

# Calcul de la matrice de corrélation sur les variables continues
matrice_corr <- cor(donnees[, vars_continues], use = "complete.obs")

# Affichage arrondi à 3 décimales
cat("\n--- Matrice de corrélation ---\n")
print(round(matrice_corr, 3))

# Visualisation de la matrice (si le package corrplot est disponible)
# install.packages("corrplot")  # décommenter si pas encore installé
library(corrplot)
corrplot(
  matrice_corr,
  method  = "color",       # Affichage en couleurs
  type    = "upper",       # Afficher seulement le triangle supérieur
  addCoef.col = "black",   # Afficher les valeurs numériques en noir
  tl.col  = "black",       # Couleur des étiquettes
  tl.srt  = 45,            # Rotation des étiquettes à 45 degrés
  title   = "Matrice de corrélation — Variables Yuka",
  mar     = c(0, 0, 2, 0)  # Marges
)


# ============================================================
# ÉTAPE 2 : Chargement des packages
# ============================================================

# Installer les packages si pas encore fait (à faire UNE seule fois)
#install.packages("MASS")
#install.packages("lmtest")
#install.packages("broom")
#install.packages("pROC")
#install.packages("brant")

# Charger les packages
library(MASS)    # polr() — modèle logit ordonné
library(lmtest)  # coeftest() — p-values
library(broom)   # tidy() — mise en forme résultats
library(pROC)    # courbe ROC / AUC
library(brant)   # test de Brant (cotes proportionnelles)

# ============================================================
# ÉTAPE 3 : Estimation des modèles
# ============================================================

library(MASS)  # pour polr()

# ------------------------------------------------------------
# 3.1 Modèle nul
# ------------------------------------------------------------

mod0 <- polr(
  score_yuka_ordonne ~ 1,
  data = donnees,
  Hess = TRUE,  #calcule la matrice hessienne
  method = "logistic"  #utilise la fonction logistique (Logit Ordonné)
)

# ------------------------------------------------------------
# 3.2 Modèle 1 : variables nutritionnelles uniquement
# ------------------------------------------------------------

mod1 <- polr(
  score_yuka_ordonne ~ calories_100g + sucres_100g + sel_100g +
    graisses_saturees_100g + nb_additifs + fibres_100g + proteines_100g,
  data = donnees,
  Hess = TRUE,
  method = "logistic"
)

# ------------------------------------------------------------
# 3.3 Modèle 2 : modèle complet
# ------------------------------------------------------------

mod2 <- polr(
  score_yuka_ordonne ~ calories_100g + sucres_100g + sel_100g +
    graisses_saturees_100g + nb_additifs + fibres_100g + proteines_100g +
    bio + ultra_transforme,
  data = donnees,
  Hess = TRUE,
  method = "logistic"
)

# ------------------------------------------------------------
# 3.4 Comparaison séquentielle des modèles
# ------------------------------------------------------------

anova(mod0, mod1, mod2, test = "Chisq")

# ------------------------------------------------------------
# 3.5 Calcul des p-values du modèle complet
# ------------------------------------------------------------

ctable <- coef(summary(mod2))

p_val <- pnorm(
  abs(ctable[, "t value"]),
  lower.tail = FALSE
) * 2

resultats_coefficients <- cbind(
  ctable,
  "p value" = round(p_val, 4)
)

print(resultats_coefficients)

# ------------------------------------------------------------
# 3.6 Odds Ratios et intervalles de confiance
# ------------------------------------------------------------

OR <- exp(coef(mod2))
IC <- exp(confint(mod2))

resultats_OR <- round(
  cbind("OR" = OR, IC),
  3
)

print(resultats_OR)

# ------------------------------------------------------------
# 3.7 Sauvegarde des modèles
# ------------------------------------------------------------

save(
  mod0,
  mod1,
  mod2,
  file = "modeles_yuka.RData"
)

list.files()


# ============================================================
# ÉTAPE 4 — QUALITÉ DU MODÈLE
# ============================================================

# --- 4.1 AIC et BIC — Comparaison des modèles ---
# AIC et BIC sont des critères de sélection de modèle
# Le modèle avec le plus PETIT AIC/BIC est le meilleur
# BIC pénalise plus le nombre de paramètres que AIC

library(MASS)
# AIC des 3 modèles
aic_resultats <- AIC(mod0, mod1, mod2)
print(aic_resultats)

# BIC des 3 modèles
bic_resultats <- BIC(mod0, mod1, mod2)
print(bic_resultats)


# --- 4.2 Pseudo-R² de McFadden ---
# Analogue au R² de la régression linéaire, mais pour les modèles qualitatifs
# Formule : 1 - (log-vraisemblance du modèle / log-vraisemblance du modèle nul)
# Échelle d'interprétation :
#   0.00 – 0.02 : mauvais
#   0.02 – 0.10 : passable
#   0.10 – 0.40 : bon 
#   > 0.40      : très bon

# Log-vraisemblances
ll_mod2 <- as.numeric(logLik(mod2))   # Modèle complet
ll_mod0 <- as.numeric(logLik(mod0))   # Modèle nul (référence)

# Calcul du pseudo-R²
pseudo_R2 <- 1 - (ll_mod2 / ll_mod0)
pseudo_R2

# --- 4.3 LR test  ---

# LR test : le modèle complet est-il globalement significatif ?
# H0 : aucune variable n'explique le score Yuka
# H1 : au moins une variable est significative

# Calcule du test du rapport de vraisemblance
LR_stat <- -2 * (as.numeric(logLik(mod0)) - as.numeric(logLik(mod2)))

# Calculer la différence de degrés de liberté
df_LR   <- length(coef(mod2)) - length(coef(mod0))

# Calculer la p-value du test global
p_value_LR <- pchisq(LR_stat, df=df_LR, lower.tail=FALSE)

# Afficher les résultats du test global
LR_stat
df_LR
p_value_LR


# --- 4.4 Test de Brant ---
# Vérifie l'hypothèse des cotes proportionnelles (Proportional Odds)
# H0 : l'effet de la variable est constant quel que soit le seuil
# H1 : l'effet varie selon le seuil → hypothèse violée

library(brant)
# Application du test sur le modèle selectionné
brant(mod2)

# --- 4.5 Courbe ROC et AUC ---
# Mesure la capacité du modèle à distinguer les "bonnes" notes des "mauvaises"
# On binarise le problème : Bon + Excellent (3+4) vs Mauvais + Mediocre (1+2)

library(pROC)

# Probabilités prédites pour chaque classe
prob_pred <- predict(mod2, type = "probs")

# Binarisation de la variable réelle :
# 1 si le produit est Bon ou Excellent, 0 sinon
y_bin <- as.numeric(donnees$score_yuka_ordonne %in% c("Bon", "Excellent"))

# Score prédit = probabilité cumulée d'être Bon OU Excellent
score_bin <- prob_pred[, "Bon"] + prob_pred[, "Excellent"]

# Calcul de la courbe ROC
roc_obj <- roc(y_bin, score_bin)
roc_obj
# Afficher la valeur de l'AUC
auc(roc_obj)

# Tracé et sauvegarde de la courbe ROC
png("courbe_roc_yuka.png", width = 800, height = 600, res = 120)

plot(
  roc_obj,
  main = paste("Courbe ROC — Logit Ordonné Yuka\nAUC =", round(auc(roc_obj), 3)),
  col  = "blue",
  lwd  = 2,
  xlab = "Taux de faux positifs (1 - Spécificité)",
  ylab = "Taux de vrais positifs (Sensibilité)"
)

# Diagonale de référence (modèle aléatoire — AUC = 0.5)
abline(a = 0, b = 1, lty = 2, col = "gray50")

legend("bottomright",
       legend = c(paste("Modèle logit ordonné (AUC =", round(auc(roc_obj), 3), ")"),
                  "Modèle aléatoire (AUC = 0.5)"),
       col  = c("blue", "gray50"),
       lwd  = c(2, 1),
       lty  = c(1, 2),
       bty  = "n")

dev.off()


# --- 4.6 Effets marginaux ---
# Les coefficients du Logit Ordonné ne sont pas directement interprétables
# Les effets marginaux donnent le changement de probabilité d'appartenir
# à CHAQUE classe Yuka quand une variable augmente d'une unité
library(margins)

# Calcul des effets marginaux moyens (Average Marginal Effects)
effets_marginaux <- margins(mod2)

# Affichage du tableau des effets marginaux
summary(effets_marginaux)

# Note d'interprétation :
# Un effet marginal négatif signifie que la variable réduit la probabilité
# d'appartenir à une classe supérieure
# Un effet marginal positif → augmente la probabilité d'une meilleure classe

# Effets marginaux sur la probabilité d'être "Excellent"
eff_excellent <- margins(mod2,
                         category = "Excellent")
summary(eff_excellent)

