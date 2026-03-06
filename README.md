Optimisation de Tournées de Véhicules (VRP)



Description

Ce projet implémente l'algorithme de Clarke \& Wright combiné à un 

clustering K-means pour résoudre un problème de tournées de véhicules 

avec plusieurs dépôts.



Technologies utilisées

\- Langage : R

\- Packages : `readxl`, `ggplot2`



Fonctionnement

1\. Chargement des clients et dépôts depuis des fichiers Excel

2\. Regroupement des clients par dépôt via K-means

3\. Calcul des distances avec la formule de Haversine

4\. Construction des tournées avec l'algorithme Clarke \& Wright

5\. Respect de la capacité des véhicules (70 unités)



Structure du projet



+-- pfc\_ameliore.R        # Script principal

+-- client.xlsx           # Données clients (non inclus)

+-- Classeur\_depot.xlsx   # Données dépôts (non inclus)

+-- README.md



Résultats

\- Groupement des clients par dépôt le plus proche

\- Tournées optimisées par véhicule

\- Résumé des coûts : routage, installation des dépôts, véhicules



Auteur

AMEZIAN Yaovi Gilbert — Projet de Fin de cycle (PFC) pour l'obtention d'un BAC+3

