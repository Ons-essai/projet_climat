# projet_climat# Analyse exploratoire des relations entre températures et précipitations en Tunisie (2000–2025)

## 1. Présentation du projet

Ce projet porte sur l'analyse exploratoire des données climatiques en Tunisie sur la période 2000–2025.

L'étude vise à analyser l'évolution des températures et des précipitations et à comparer deux régions : le Nord-Centre et le Sud-Centre.

## 2. Objectifs

- Étudier l'évolution des températures au cours de la période 2000–2025.
- Analyser la variabilité des précipitations.
- Comparer les caractéristiques climatiques des deux régions.
- Étudier les relations statistiques entre les variables climatiques.
- Identifier les principales tendances climatiques.

## 3. Source des données

Les données utilisées proviennent de la plateforme **NASA POWER** (Prediction Of Worldwide Energy Resources).

- Période d'étude : 2000–2025.
- Zone géographique : Tunisie.
- Régions étudiées : Nord-Centre et Sud-Centre.
- Format des données : CSV.

## 4. Variables étudiées

- `T2M` : Température moyenne à 2 mètres.
- `T2M_MAX` : Température maximale à 2 mètres.
- `PRECTOTCORR` : Précipitations corrigées.
- `RH2M` : Humidité relative à 2 mètres.
- `WS10M` : Vitesse du vent à 10 mètres.

## 5. Méthodologie

Le travail comprend les étapes suivantes :

1. Extraction des données depuis l'API NASA POWER.
2. Préparation et nettoyage des données.
3. Analyse exploratoire et statistique.
4. Étude des tendances et des relations entre les variables.
5. Réalisation de visualisations avec le package `ggplot2`.

## 6. Outils utilisés

- R
- NASA POWER API
- ggplot2
- dplyr
- tidyr
- readr

## 7. Exécution du code

1. Télécharger le fichier `analyse_climat_tunisie.R`.
2. Ouvrir le fichier dans R ou RStudio.
3. Installer les packages nécessaires s'ils ne sont pas déjà installés.
4. Exécuter le script.

## 8. Auteur

**Ons Boukhris**  
École Supérieure de la Statistique et de l'Analyse de l'Information (ESSAI).
