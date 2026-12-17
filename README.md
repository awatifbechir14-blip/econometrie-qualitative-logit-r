# Économétrie qualitative sous R — logit ordonné (Yuka) et logit binaire (CDP Survey)

Projet réalisé dans le cadre du cours d'économétrie qualitative du Master BIDABI (Big Data, Analyse & Business Intelligence), Université Sorbonne Paris Nord, année 2025-2026, sous la supervision de Mme Imen Ghattassi.

Le projet compare deux modèles à variable dépendante qualitative, tous deux estimés sous **R** :

| | Partie 1 — Notation Yuka | Partie 2 — CDP Survey |
|---|---|---|
| **Question** | Quelles caractéristiques d'un produit expliquent sa note Yuka ? | Qu'est-ce qui pousse une entreprise de l'EURO STOXX 600 à répondre au CDP Survey ? |
| **Variable à expliquer** | Note ordonnée en 4 classes : Mauvais < Médiocre < Bon < Excellent | Réponse au questionnaire (0 / 1) |
| **Modèle** | Logit ordonné (`MASS::polr`) | Logit binaire (`glm`) |
| **Échantillon** | 1 000 produits alimentaires | 552 entreprises (313 répondantes, 239 non répondantes) |
| **Script** | [`R/01_yuka_logit_ordonne.R`](R/01_yuka_logit_ordonne.R) | [`R/02_cdp_logit_binaire.R`](R/02_cdp_logit_binaire.R) |

## Démarche

Les deux parties suivent le même enchaînement :

1. **Préparation des données** : conversion des types, suppression des identifiants, recodage, transformation logarithmique des variables de taille (partie 2), contrôle des valeurs manquantes.
2. **Statistiques descriptives** : statistiques globales et par groupe, tests du χ² ou de comparaison de moyennes, matrice de corrélation et contrôle de la multicolinéarité.
3. **Estimation de trois modèles emboîtés** : modèle nul, modèle restreint, modèle complet, comparés par test du rapport de vraisemblance (ANOVA séquentielle), AIC et BIC.
4. **Qualité et interprétation** : pseudo-R² de McFadden, test du rapport de vraisemblance, courbe ROC et AUC, effets marginaux moyens, odds ratios avec intervalles de confiance.

## Résultats principaux

### Partie 1 — Notation Yuka (logit ordonné)

Répartition des 1 000 produits : 368 Mauvais, 269 Médiocre, 230 Bon, 133 Excellent.

| Indicateur du modèle complet | Valeur |
|---|---|
| Test du rapport de vraisemblance | 2 323,4 (9 degrés de liberté, p < 2,2e-16) |
| Pseudo-R² de McFadden | 0,875 |
| AUC (Bon + Excellent contre Mauvais + Médiocre) | 0,9967 |
| Test de Brant (hypothèse des cotes proportionnelles) | p = 0,35 |
| AIC / BIC | 355,4 / 414,3 |

Lecture : les 9 variables sont significatives au seuil de 0,1 %. Le sel et l'ultra-transformation sont les facteurs les plus pénalisants, le label bio et les fibres les principaux leviers d'amélioration de la note. Le modèle ajuste les données de façon très serrée (odds ratios très éloignés de 1 pour certaines variables), ce qui invite à la prudence dans l'interprétation des ordres de grandeur.

### Partie 2 — CDP Survey (logit binaire)

| Variable | Odds ratio | Significativité |
|---|---|---|
| Comité de développement durable (CSR) | 2,726 [1,590 ; 4,758] | p < 0,001 |
| Score environnemental (EPS) | 1,020 [1,011 ; 1,030] | p < 0,001 |
| log(effectif) | 1,212 [1,074 ; 1,373] | p = 0,002 |
| Board indépendant, log(capitalisation), profit, ROIC | — | non significatives |

| Qualité du modèle complet | Valeur |
|---|---|
| Pseudo-R² de McFadden | 0,1291 |
| Test de Hosmer-Lemeshow | p = 0,2843 |
| AUC | 0,7408 |
| AIC (mod0 / mod1 / mod2) | 757,28 / 683,67 / 673,75 |
| BIC (mod0 / mod1 / mod2) | 761,60 / 700,93 / 708,26 |

Le modèle complet est retenu : l'AIC le préfère et l'ajout des variables de gouvernance améliore significativement le modèle (ANOVA séquentielle, p = 0,0013), même si le BIC favorise le modèle restreint. Les figures du rapport sont dans [`graphiques_rapport/`](graphiques_rapport/).

Limites relevées dans le rapport : absence de variables sectorielles, données en coupe transversale (associations, pas de causalité), biais de volontariat, instabilité des variables financières (valeurs extrêmes).

## Structure du dépôt

```
├── R/
│   ├── 01_yuka_logit_ordonne.R      # Partie 1 : nettoyage, descriptif, estimation, qualité
│   └── 02_cdp_logit_binaire.R       # Partie 2 : nettoyage, descriptif, estimation, qualité, figures
├── graphiques_rapport/              # 9 figures produites par le script de la partie 2
├── docs/
│   └── Rapport_CDP_Survey_logit_binaire.pdf   # rapport de la partie 2
├── data/
│   └── README.md                    # fichiers de données attendus (non versionnés)
└── README.md
```

## Reproduire l'analyse

Packages R utilisés : `MASS`, `lmtest`, `broom`, `pROC`, `brant`, `margins`, `corrplot` (partie 1) ; `readxl`, `MASS`, `lmtest`, `broom`, `ResourceSelection`, `pROC`, `margins` (partie 2).

1. Placer les fichiers de données (voir [`data/README.md`](data/README.md)) dans le répertoire de travail.
2. Exécuter les scripts dans l'ordre, par exemple avec `source("R/01_yuka_logit_ordonne.R")` depuis la racine du projet.

## Auteures et contributions

- **Awatif Bechir Youssouf** — partie 1 : nettoyage des données, statistiques descriptives, qualité du modèle et effets marginaux ; partie 2 : chargement et nettoyage, spécification et estimation du modèle, et rédaction des sections introduction, cadre théorique (fondements), spécification, estimation et interprétation du rapport.
- **Nabiha Mahfooz** — co-autrice du rapport de la partie 2.

Le projet a été mené en binôme, chaque partie étant répartie entre les deux membres.

## Sources

- Rapport de projet : [`docs/Rapport_CDP_Survey_logit_binaire.pdf`](docs/Rapport_CDP_Survey_logit_binaire.pdf) (bibliographie complète en fin de rapport).
- Données de la partie 2 : base Refinitiv, EURO STOXX 600.
