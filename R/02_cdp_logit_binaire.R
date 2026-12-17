# ============================================================
# PROJET ECONOMETRIE QUALITATIVE — Partie 2 : CDP Survey
# ============================================================


# ============================================================
# ÉTAPE 0 — CHARGEMENT ET NETTOYAGE DES DONNÉES
# ============================================================

# Nettoyer l'environnement R pour partir sur une base vide
rm(list = ls())

# --- 0.1 Packages nécessaires ---
library(readxl)    # lecture fichier Excel
library(MASS)      # logLik() pour les modèles glm
library(lmtest)    # coeftest() — tests sur les coefficients
library(broom)     # tidy() — mise en forme des résultats

# --- 0.2 Chargement du fichier Excel ---
BaseEuro <- read_excel("stoxx_600_donnees_270426_projetBIDABI.xlsx")

# Vérification rapide après chargement
dim(BaseEuro)   
str(BaseEuro)       # vérifier les types de chaque colonne
head(BaseEuro, 3)   # aperçu des 3 premières lignes

# --- 0.3 Suppression des colonnes inutiles ---
# "...1" numéro de ligne inutile
# Identifier (RIC) : code boursier, pas une variable explicative
# ISIN Code    : identifiant financier, pas une variable explicative
BaseEuro <- BaseEuro[, !names(BaseEuro) %in% c( "...1", "Identifier (RIC)",
                                                "ISIN Code"
)]

# Vérification :
dim(BaseEuro)  # 552 8
names(BaseEuro)

# --- 0.4 Encodage de CSR en variable binaire ---
# La variable CSR Sustainability Committee prend les valeurs "Y" ou "N"
# On la transforme en 0/1 pour l'intégrer dans le modèle logit
# Y (avoir un comité CSR) → 1
# N (ne pas avoir de comité CSR) → 0
BaseEuro$CSR_bin <- ifelse(
  BaseEuro$`CSR Sustainability Committee` == "Y", 1, 0
)

# Vérification de l'encodage
table(BaseEuro$CSR_bin)
# 106 entreprises sans comité CSR
# et 446 entreprises avec comité CSR

# --- 0.5 Log-transformation de Market Cap et EMPLOYEES ---
# Ces deux variables ont des distributions très asymétriques :
# certaines entreprises ont des dizaines de milliards de capitalisation
# et des centaines de milliers d'employés, d'autres sont beaucoup plus petites.
# La log-transformation stabilise les estimations et rend
# l'effet des variables plus linéaire.
# On ajoute 1 à EMPLOYEES pour éviter log(0) si jamais une valeur est nulle.
BaseEuro$log_MarketCap  <- log(BaseEuro$`Market Cap`)
BaseEuro$log_EMPLOYEES  <- log(BaseEuro$EMPLOYEES + 1)

# Vérification : les distributions doivent être moins asymétriques
summary(BaseEuro$`Market Cap`)    # avant transformation
summary(BaseEuro$log_MarketCap)   # après transformation
summary(BaseEuro$EMPLOYEES)       # avant transformation
summary(BaseEuro$log_EMPLOYEES)   # après transformation

# --- 0.6 Vérification des valeurs manquantes ---
colSums(is.na(BaseEuro))

# --- 0.7 Vérification finale des types ---                               : num — binaire (0/1)
str(BaseEuro)

# Résumé statistique global pour une première vue d'ensemble
summary(BaseEuro)


# ============================================================
# ÉTAPE 1 — STATISTIQUES DESCRIPTIVES
# ============================================================

# Variables continues utilisées dans l'analyse
vars_cont <- c(
  "Environment Pillar Score",
  "Value - Board Structure/Independent Board Members",
  "log_MarketCap",
  "log_EMPLOYEES",
  "PROFIT",
  "RETURN ON INVESTED CAPITAL"
)

# ------------------------------------------------------------
# 1.0 — Équilibre de l'échantillon
# ------------------------------------------------------------

cat("\n===== 1.0 Distribution de la variable dépendante Res.= =====\n")

tab_res <- table(BaseEuro$`Res.=`)
print(tab_res)

cat("\nTaux de réponse (%) :\n")
print(round(prop.table(tab_res) * 100, 2))

# Lecture attendue :
# 0 = entreprises qui ne répondent pas au CDP Survey
# 1 = entreprises qui répondent au CDP Survey
# L'échantillon est relativement équilibré.

# ------------------------------------------------------------
# 1.1 — Statistiques descriptives globales
# ------------------------------------------------------------

cat("\n===== 1.1 Statistiques globales — variables continues =====\n")

# Résumé statistique classique
print(summary(BaseEuro[, vars_cont]))

# Écarts-types
cat("\nÉcarts-types :\n")
print(round(sapply(BaseEuro[, vars_cont], sd, na.rm = TRUE), 4))

# Tableau plus propre pour le rapport
cat("\nTableau descriptif complet :\n")

stats_globales <- data.frame(
  Variable = vars_cont,
  Moyenne = sapply(BaseEuro[, vars_cont], mean, na.rm = TRUE),
  Ecart_type = sapply(BaseEuro[, vars_cont], sd, na.rm = TRUE),
  Minimum = sapply(BaseEuro[, vars_cont], min, na.rm = TRUE),
  Mediane = sapply(BaseEuro[, vars_cont], median, na.rm = TRUE),
  Maximum = sapply(BaseEuro[, vars_cont], max, na.rm = TRUE)
)

print(round(stats_globales[, -1], 4))
print(stats_globales)

# Variable qualitative CSR
cat("\n===== Variable qualitative : CSR Sustainability Committee =====\n")

tab_csr <- table(BaseEuro$`CSR Sustainability Committee`)
print(tab_csr)

cat("\nProportions CSR (%) :\n")
print(round(prop.table(tab_csr) * 100, 2))

# ------------------------------------------------------------
# 1.2 — Statistiques par groupe
# ------------------------------------------------------------

cat("\n===== 1.2 Moyennes par groupe : Res.=0 vs Res.=1 =====\n")

stats_groupe <- aggregate(
  . ~ `Res.=`,
  data = BaseEuro[, c("Res.=", vars_cont)],
  FUN = mean
)

print(round(stats_groupe, 4))

# Lecture :
# Cette comparaison permet d'observer si les répondants au CDP Survey
# présentent un profil différent des non-répondants.

# ------------------------------------------------------------
# 1.3 — Tests statistiques
# ------------------------------------------------------------

cat("\n===== 1.3 Tests de moyenne de Welch par variable =====\n")

resultats_ttest <- data.frame(
  Variable = character(),
  Statistique_t = numeric(),
  P_value = numeric(),
  Significativite = character()
)

for (var in vars_cont) {
  
  res <- t.test(BaseEuro[[var]] ~ BaseEuro$`Res.=`)
  
  signif <- ifelse(res$p.value < 0.001, "***",
                   ifelse(res$p.value < 0.01, "**",
                          ifelse(res$p.value < 0.05, "*", "")))
  
  cat(sprintf(
    "%-55s | t = %6.3f | p-value = %.4f %s\n",
    var,
    as.numeric(res$statistic),
    res$p.value,
    signif
  ))
  
  resultats_ttest <- rbind(
    resultats_ttest,
    data.frame(
      Variable = var,
      Statistique_t = as.numeric(res$statistic),
      P_value = res$p.value,
      Significativite = signif
    )
  )
}

cat("\nTableau récapitulatif des t-tests :\n")
print(resultats_ttest)

cat("\nLecture : *** p < 0.001 ; ** p < 0.01 ; * p < 0.05\n")

# Test du Khi² : CSR × Res.=
cat("\n===== Test du Khi² : CSR × Res.= =====\n")

tab_csr_res <- table(BaseEuro$CSR_bin, BaseEuro$`Res.=`)
print(tab_csr_res)

chisq_result <- chisq.test(tab_csr_res)
print(chisq_result)

# Lecture :
# Une p-value faible indique une association statistiquement significative
# entre la présence d'un comité CSR et la réponse au CDP Survey.

# ------------------------------------------------------------
# 1.4 — Matrice de corrélation et multicolinéarité
# ------------------------------------------------------------

cat("\n===== 1.4 Matrice de corrélation de Pearson =====\n")

matrice_corr <- cor(BaseEuro[, vars_cont], use = "complete.obs")
print(round(matrice_corr, 3))

# Lecture :
# Une corrélation supérieure à 0.8 en valeur absolue peut signaler
# un risque de multicolinéarité entre deux variables explicatives.

# ------------------------------------------------------------
# 1.5 — Visualisations
# ------------------------------------------------------------

cat("\n===== 1.5 Visualisations =====\n")

# Boxplots par groupe Res.=
par(mfrow = c(2, 3), mar = c(4, 4, 3, 1))

labels_courts <- c(
  "EPS",
  "Board (%)",
  "log(MarketCap)",
  "log(Employés)",
  "Profit (%)",
  "ROIC (%)"
)

for (i in seq_along(vars_cont)) {
  boxplot(
    BaseEuro[[vars_cont[i]]] ~ BaseEuro$`Res.=`,
    main = labels_courts[i],
    names = c("Non-répondants", "Répondants"),
    col = c("coral", "lightblue"),
    ylab = labels_courts[i],
    xlab = "Réponse au CDP Survey"
  )
}

# Barplot CSR par groupe
par(mfrow = c(1, 1))

tab_csr_groupe <- table(
  BaseEuro$`CSR Sustainability Committee`,
  BaseEuro$`Res.=`
)

barplot(
  prop.table(tab_csr_groupe, margin = 2) * 100,
  beside = TRUE,
  col = c("coral", "lightblue"),
  legend.text = c("Sans comité CSR (N)", "Avec comité CSR (Y)"),
  args.legend = list(x = "topleft"),
  names.arg = c("Non-répondants", "Répondants"),
  ylab = "Proportion (%)",
  main = "Présence d'un comité CSR par groupe"
)


# ============================================================
# ÉTAPE 3 — ESTIMATION DU MODÈLE ET SÉLECTION
# ============================================================

# --- 3.1 Modèle nul (mod0) ---
# Modèle sans variables explicatives 
mod0 <- glm(
  `Res.=` ~ 1,
  data   = BaseEuro,
  family = binomial(link = "logit")
)
summary(mod0)

# --- 3.2 Modèle restreint (mod1) ---
# Variables de performance environnementale et de taille uniquement
# Sans les variables de gouvernance (Board, CSR)
mod1 <- glm(
  `Res.=` ~ `Environment Pillar Score` +
    log_MarketCap +
    log_EMPLOYEES,
  data   = BaseEuro,
  family = binomial(link = "logit")
)
summary(mod1)

# --- 3.3 Modèle complet (mod2) ---
# Toutes les variables explicatives disponibles
mod2 <- glm(
  `Res.=` ~ `Environment Pillar Score` +
    `Value - Board Structure/Independent Board Members` +
    log_MarketCap +
    log_EMPLOYEES +
    PROFIT +
    `RETURN ON INVESTED CAPITAL` +
    CSR_bin,
  data   = BaseEuro,
  family = binomial(link = "logit")
)
summary(mod2)

# --- 3.4 Comparaison séquentielle ANOVA ---
anova(mod0, mod1, mod2, test = "Chisq")

# --- 3.5 Résultats du modèle complet ---
resultats <- tidy(mod2)
print(resultats)

# Affichage formaté avec significativité
coefs <- summary(mod2)$coefficients
print(round(coefs, 4))

# --- 3.6 Odds Ratios et intervalles de confiance ---

OR <- exp(coef(mod2)) #odds Ratios
IC <- exp(confint(mod2)) #Intervalles de confiance

tableau_OR <- round(cbind("Odds Ratio" = OR, IC), 3)
print(tableau_OR)

# --- 3.7 Probabilités prédites pour des profils types ---

profils <- data.frame(
  `Environment Pillar Score`                          = c(30, 65, 90),
  `Value - Board Structure/Independent Board Members` = c(40, 65, 80),
  log_MarketCap  = c(log(2e9),  log(15e9),  log(100e9)),
  log_EMPLOYEES  = c(log(1000), log(15000), log(100000)),
  PROFIT         = c(5,  15, 50),
  `RETURN ON INVESTED CAPITAL` = c(5, 10, 15),
  CSR_bin        = c(0, 1, 1),
  check.names    = FALSE
)

prob_predites <- predict(mod2, newdata = profils, type = "response")
print(data.frame(
  Profil  = c("1 - Petite entreprise, faible EPS, sans CSR",
              "2 - Entreprise moyenne, EPS moyen, avec CSR",
              "3 - Grande entreprise, EPS élevé, avec CSR"),
  P_CDP   = round(prob_predites, 3)
))

# --- 3.8 Sauvegarde du modèle ---
save(mod0, mod1, mod2, BaseEuro,
     file = "modeles_stoxx600.RData")


# ============================================================
# ÉTAPE 4 — QUALITÉ DU MODÈLE ET EFFETS MARGINAUX
# ============================================================

library(ResourceSelection)   # hoslem.test()
library(pROC)                # roc(), auc()
library(margins)             # margins(), effets marginaux

# ------------------------------------------------------------
# 4.1 — AIC et BIC des trois modèles
# ------------------------------------------------------------

cat("\n===== 4.1 AIC / BIC des trois modèles =====\n")

cat("\n--- AIC ---\n")
print(AIC(mod0, mod1, mod2))

cat("\n--- BIC ---\n")
print(BIC(mod0, mod1, mod2))

# Lecture :
# L'AIC et le BIC permettent de comparer les modèles.
# Plus la valeur est faible, meilleur est le compromis entre qualité d'ajustement
# et complexité du modèle.

# ------------------------------------------------------------
# 4.2 — Pseudo-R² de McFadden
# ------------------------------------------------------------

cat("\n===== 4.2 Pseudo-R² de McFadden =====\n")

pseudo_R2 <- 1 - (as.numeric(logLik(mod2)) / as.numeric(logLik(mod0)))

cat("Pseudo-R² McFadden :", round(pseudo_R2, 4), "\n")

# Échelle indicative :
# 0.00–0.02 : faible
# 0.02–0.10 : passable
# 0.10–0.40 : bon
# > 0.40 : très bon

# ------------------------------------------------------------
# 4.3 — Test de Hosmer-Lemeshow
# ------------------------------------------------------------

cat("\n===== 4.3 Test de Hosmer-Lemeshow =====\n")

hoslem_result <- hoslem.test(
  x = BaseEuro$`Res.=`,
  y = fitted(mod2),
  g = 10
)

print(hoslem_result)

# Lecture :
# Si la p-value est supérieure à 0.05, on ne rejette pas l'hypothèse
# d'un bon ajustement global du modèle.

# ------------------------------------------------------------
# 4.4 — Courbe ROC et AUC
# ------------------------------------------------------------

cat("\n===== 4.4 Courbe ROC et AUC =====\n")

prob_pred <- predict(mod2, type = "response")

roc_obj <- roc(
  response = BaseEuro$`Res.=`,
  predictor = prob_pred,
  levels = c(0, 1),
  direction = "<"
)

auc_value <- auc(roc_obj)

cat("AUC :", round(auc_value, 4), "\n")

# Tracé de la courbe ROC
plot(
  roc_obj,
  main = paste0("Courbe ROC — AUC = ", round(auc_value, 3)),
  col = "steelblue",
  lwd = 2
)

abline(a = 0, b = 1, lty = 2, col = "gray50")

legend(
  "bottomright",
  legend = c(
    paste0("mod2 — AUC = ", round(auc_value, 3)),
    "Modèle aléatoire"
  ),
  col = c("steelblue", "gray50"),
  lwd = c(2, 1),
  lty = c(1, 2)
)

# Lecture :
# AUC > 0.7 : bon pouvoir discriminant
# AUC > 0.8 : excellent pouvoir discriminant

# ------------------------------------------------------------
# 4.5 — Effets marginaux moyens
# ------------------------------------------------------------

cat("\n===== 4.5 Effets marginaux moyens =====\n")

effets_marginaux <- margins(mod2)
summary_effets <- summary(effets_marginaux)

print(summary_effets)

# Lecture :
# Les effets marginaux indiquent l'effet moyen d'une variation d'une unité
# d'une variable explicative sur la probabilité de répondre au CDP Survey.

# ------------------------------------------------------------
# 4.6 — Effet discret moyen de CSR_bin
# ------------------------------------------------------------

cat("\n===== 4.6 Effet discret moyen de CSR_bin =====\n")

BaseEuro_CSR0 <- BaseEuro
BaseEuro_CSR1 <- BaseEuro

BaseEuro_CSR0$CSR_bin <- 0
BaseEuro_CSR1$CSR_bin <- 1

prob_CSR0 <- predict(mod2, newdata = BaseEuro_CSR0, type = "response")
prob_CSR1 <- predict(mod2, newdata = BaseEuro_CSR1, type = "response")

effet_discret_CSR <- mean(prob_CSR1 - prob_CSR0)

cat("Effet discret moyen de CSR_bin :", round(effet_discret_CSR, 4), "\n")

# Lecture :
# Cet effet mesure la variation moyenne de probabilité associée au passage
# de CSR_bin = 0 à CSR_bin = 1.

# ------------------------------------------------------------
# 4.7 — Tableau récapitulatif des métriques de qualité
# ------------------------------------------------------------

cat("\n===== Tableau récapitulatif — qualité de mod2 =====\n")

tableau_qualite <- data.frame(
  Metrique = c(
    "AIC mod2",
    "BIC mod2",
    "Pseudo-R² McFadden",
    "AUC ROC",
    "Hosmer-Lemeshow p-value",
    "Effet discret moyen CSR"
  ),
  Valeur = c(
    AIC(mod2),
    BIC(mod2),
    pseudo_R2,
    as.numeric(auc_value),
    hoslem_result$p.value,
    effet_discret_CSR
  )
)

print(tableau_qualite)

cat("\n===== Version arrondie du tableau récapitulatif =====\n")
tableau_qualite_arrondi <- tableau_qualite
tableau_qualite_arrondi$Valeur <- round(tableau_qualite_arrondi$Valeur, 4)
print(tableau_qualite_arrondi)


# ============================================================
# GRAPHIQUES POUR RENDRE LE RAPPORT VISUEL
# ============================================================

# Packages nécessaires
library(pROC)
library(margins)
library(ResourceSelection)

# Création d'un dossier pour enregistrer les graphiques
if (!dir.exists("graphiques_rapport")) {
  dir.create("graphiques_rapport")
}

# Couleurs simples
col1 <- "lightblue"
col2 <- "coral"
col3 <- "gray80"
col4 <- "steelblue"
col5 <- "gray50"

# ============================================================
# FIGURE 1 — Distribution de la variable dépendante Res.=
# ============================================================

tab_res <- table(BaseEuro$`Res.=`)
pct_res <- round(prop.table(tab_res) * 100, 1)

png("graphiques_rapport/figure1_distribution_res.png",
    width = 1000, height = 650, res = 130)

par(mar = c(5, 5, 4, 2))

bp1 <- barplot(
  tab_res,
  names.arg = c("Non-répondants", "Répondants"),
  col = c(col2, col1),
  border = "gray40",
  ylim = c(0, max(tab_res) + 80),
  ylab = "Nombre d'entreprises",
  main = "Distribution de la variable dépendante Res.="
)

text(
  x = bp1,
  y = tab_res + 35,
  labels = paste0(tab_res, "\n", pct_res, "%"),
  font = 2
)

dev.off()

# ============================================================
# FIGURE 2 — Présence du comité CSR par groupe
# ============================================================

tab_csr_groupe <- table(
  BaseEuro$`CSR Sustainability Committee`,
  BaseEuro$`Res.=`
)

prop_csr <- prop.table(tab_csr_groupe, margin = 2) * 100

png("graphiques_rapport/figure2_csr_par_groupe.png",
    width = 1000, height = 650, res = 130)

par(mar = c(5, 5, 4, 2))

bp2 <- barplot(
  prop_csr,
  beside = TRUE,
  col = c(col2, col1),
  border = "gray40",
  ylim = c(0, 110),
  names.arg = c("Non-répondants", "Répondants"),
  ylab = "Proportion (%)",
  main = "Présence d'un comité CSR par groupe",
  legend.text = c("Sans comité CSR (N)", "Avec comité CSR (Y)"),
  args.legend = list(x = "topleft", bty = "n")
)

text(
  x = bp2,
  y = prop_csr + 5,
  labels = paste0(round(prop_csr, 1), "%"),
  font = 2,
  cex = 0.8
)

dev.off()

# ============================================================
# FIGURE 3 — Écarts moyens entre répondants et non-répondants
# ============================================================

stats_groupe <- aggregate(
  . ~ `Res.=`,
  data = BaseEuro[, c("Res.=", vars_cont)],
  FUN = mean
)

ecarts <- as.numeric(stats_groupe[2, -1] - stats_groupe[1, -1])

noms_courts <- c(
  "EPS",
  "Board (%)",
  "log(MarketCap)",
  "log(Employés)",
  "Profit (%)",
  "ROIC (%)"
)

png("graphiques_rapport/figure3_ecarts_moyens.png",
    width = 1100, height = 700, res = 130)

par(mar = c(5, 9, 4, 2))

couleurs_ecarts <- ifelse(ecarts >= 0, col1, col2)

bp3 <- barplot(
  ecarts,
  horiz = TRUE,
  names.arg = noms_courts,
  las = 1,
  col = couleurs_ecarts,
  border = "gray40",
  xlab = "Écart moyen : répondants - non-répondants",
  main = "Écarts moyens entre répondants et non-répondants"
)

abline(v = 0, col = "gray40", lwd = 2)

text(
  x = ifelse(ecarts >= 0, ecarts + 0.8, ecarts - 0.8),
  y = bp3,
  labels = round(ecarts, 2),
  font = 2,
  cex = 0.8
)

dev.off()

# ============================================================
# FIGURE 4 — Boxplots par groupe
# ============================================================

png("graphiques_rapport/figure4_boxplots_groupes.png",
    width = 1200, height = 900, res = 130)

par(mfrow = c(2, 3), mar = c(4, 4, 3, 1))

labels_courts <- c(
  "EPS",
  "Board (%)",
  "log(MarketCap)",
  "log(Employés)",
  "Profit (%)",
  "ROIC (%)"
)

for (i in seq_along(vars_cont)) {
  boxplot(
    BaseEuro[[vars_cont[i]]] ~ BaseEuro$`Res.=`,
    main = labels_courts[i],
    names = c("Non-répondants", "Répondants"),
    col = c(col2, col1),
    border = "gray40",
    ylab = labels_courts[i],
    xlab = "Réponse au CDP Survey"
  )
}

dev.off()

# ============================================================
# FIGURE 5 — Matrice de corrélation
# ============================================================

matrice_corr <- cor(BaseEuro[, vars_cont], use = "complete.obs")

noms_corr <- c(
  "EPS",
  "Board",
  "log MarketCap",
  "log Employés",
  "Profit",
  "ROIC"
)

png("graphiques_rapport/figure5_matrice_correlation.png",
    width = 1000, height = 850, res = 130)

par(mar = c(7, 7, 4, 6))

palette_corr <- colorRampPalette(c("lightblue", "white", "coral"))(100)

image(
  1:ncol(matrice_corr),
  1:nrow(matrice_corr),
  t(matrice_corr[nrow(matrice_corr):1, ]),
  col = palette_corr,
  axes = FALSE,
  xlab = "",
  ylab = "",
  main = "Matrice de corrélation de Pearson"
)

axis(1, at = 1:6, labels = noms_corr, las = 2, cex.axis = 0.8)
axis(2, at = 1:6, labels = rev(noms_corr), las = 1, cex.axis = 0.8)

for (i in 1:nrow(matrice_corr)) {
  for (j in 1:ncol(matrice_corr)) {
    text(
      j,
      nrow(matrice_corr) - i + 1,
      labels = round(matrice_corr[i, j], 2),
      cex = 0.8,
      font = 2
    )
  }
}

box()

dev.off()

# ============================================================
# FIGURE 6 — Comparaison AIC / BIC des modèles
# ============================================================

aic_values <- AIC(mod0, mod1, mod2)$AIC
bic_values <- BIC(mod0, mod1, mod2)$BIC

comparaison_modeles <- rbind(
  AIC = aic_values,
  BIC = bic_values
)

colnames(comparaison_modeles) <- c("mod0", "mod1", "mod2")

png("graphiques_rapport/figure6_aic_bic.png",
    width = 1000, height = 650, res = 130)

par(mar = c(5, 5, 4, 2))

bp6 <- barplot(
  comparaison_modeles,
  beside = TRUE,
  col = c(col1, col2),
  border = "gray40",
  ylim = c(0, max(comparaison_modeles) + 80),
  ylab = "Valeur",
  main = "Comparaison des modèles par AIC et BIC",
  legend.text = c("AIC", "BIC"),
  args.legend = list(x = "topright", bty = "n")
)

text(
  x = bp6,
  y = comparaison_modeles + 25,
  labels = round(comparaison_modeles, 1),
  cex = 0.75,
  font = 2
)

dev.off()

# ============================================================
# FIGURE 7 — Courbe ROC
# ============================================================

prob_pred <- predict(mod2, type = "response")

roc_obj <- roc(
  response = BaseEuro$`Res.=`,
  predictor = prob_pred,
  levels = c(0, 1),
  direction = "<"
)

auc_value <- auc(roc_obj)

png("graphiques_rapport/figure7_courbe_roc.png",
    width = 1000, height = 750, res = 130)

par(mar = c(5, 5, 4, 2))

plot(
  roc_obj,
  main = paste0("Courbe ROC — AUC = ", round(auc_value, 3)),
  col = col4,
  lwd = 2,
  legacy.axes = TRUE
)

abline(a = 0, b = 1, lty = 2, col = col5)

legend(
  "bottomright",
  legend = c(
    paste0("mod2 — AUC = ", round(auc_value, 3)),
    "Modèle aléatoire"
  ),
  col = c(col4, col5),
  lwd = c(2, 1),
  lty = c(1, 2),
  bty = "n"
)

dev.off()

# ============================================================
# FIGURE 8 — Effets marginaux moyens
# ============================================================

effets_marginaux <- margins(mod2)
summary_effets <- summary(effets_marginaux)

# Noms plus simples pour le graphique
noms_ame <- c(
  "CSR",
  "EPS",
  "log(Employés)",
  "log(MarketCap)",
  "Profit",
  "ROIC",
  "Board"
)

ame_values <- summary_effets$AME

png("graphiques_rapport/figure8_effets_marginaux.png",
    width = 1100, height = 700, res = 130)

par(mar = c(5, 9, 4, 2))

couleurs_ame <- ifelse(ame_values >= 0, col1, col2)

bp8 <- barplot(
  ame_values,
  horiz = TRUE,
  names.arg = noms_ame,
  las = 1,
  col = couleurs_ame,
  border = "gray40",
  xlab = "Effet marginal moyen",
  main = "Effets marginaux moyens du modèle logit complet"
)

abline(v = 0, col = "gray40", lwd = 2)

text(
  x = ifelse(ame_values >= 0, ame_values + 0.015, ame_values - 0.015),
  y = bp8,
  labels = paste0(round(ame_values * 100, 2), " pts"),
  font = 2,
  cex = 0.8
)

dev.off()

# ============================================================
# FIGURE 9 — Synthèse des métriques de qualité
# ============================================================

pseudo_R2 <- 1 - (as.numeric(logLik(mod2)) / as.numeric(logLik(mod0)))

hoslem_result <- hoslem.test(
  x = BaseEuro$`Res.=`,
  y = fitted(mod2),
  g = 10
)

BaseEuro_CSR0 <- BaseEuro
BaseEuro_CSR1 <- BaseEuro

BaseEuro_CSR0$CSR_bin <- 0
BaseEuro_CSR1$CSR_bin <- 1

effet_discret_CSR <- mean(
  predict(mod2, newdata = BaseEuro_CSR1, type = "response") -
    predict(mod2, newdata = BaseEuro_CSR0, type = "response")
)

tableau_qualite <- data.frame(
  Metrique = c(
    "AIC mod2",
    "BIC mod2",
    "Pseudo-R²",
    "AUC ROC",
    "Hosmer p-value",
    "Effet CSR"
  ),
  Valeur = c(
    AIC(mod2),
    BIC(mod2),
    pseudo_R2,
    as.numeric(auc_value),
    hoslem_result$p.value,
    effet_discret_CSR
  )
)

png("graphiques_rapport/figure9_synthese_qualite.png",
    width = 1100, height = 700, res = 130)

par(mar = c(2, 2, 4, 2))
plot.new()

title(
  main = "Synthèse des indicateurs de qualité du modèle mod2",
  cex.main = 1.2
)

x_positions <- c(0.2, 0.5, 0.8, 0.2, 0.5, 0.8)
y_positions <- c(0.65, 0.65, 0.65, 0.30, 0.30, 0.30)

for (i in 1:nrow(tableau_qualite)) {
  
  rect(
    x_positions[i] - 0.12,
    y_positions[i] - 0.10,
    x_positions[i] + 0.12,
    y_positions[i] + 0.10,
    col = ifelse(i %% 2 == 0, "gray90", "lightblue"),
    border = "gray40"
  )
  
  text(
    x_positions[i],
    y_positions[i] + 0.035,
    labels = tableau_qualite$Metrique[i],
    font = 2,
    cex = 0.85
  )
  
  text(
    x_positions[i],
    y_positions[i] - 0.035,
    labels = round(tableau_qualite$Valeur[i], 4),
    font = 2,
    cex = 1.1
  )
}

dev.off()

