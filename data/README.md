# Données

Les fichiers de données ne sont pas versionnés dans ce dépôt.

| Fichier attendu | Utilisé par | Contenu |
|---|---|---|
| `jeu_donnees_yuka.csv` | `R/01_yuka_logit_ordonne.R` | 1 000 produits alimentaires, 9 variables explicatives et la note Yuka ordonnée en 4 classes (séparateur `;`) |
| `stoxx_600_donnees_270426_projetBIDABI.xlsx` | `R/02_cdp_logit_binaire.R` | 552 entreprises de l'EURO STOXX 600, base issue de la plateforme Refinitiv (voir le rapport) |

Les scripts lisent ces fichiers dans le répertoire de travail R : placez-les à la racine du projet avant de lancer les scripts.
