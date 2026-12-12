# Analyse des disparités départementales en santé mentale en France : déterminants structurels et effets de la pandémie de COVID-19

---

## Aperçu du projet
- **Thématique** : Santé mentale
- **Période étudiée** : 2015-2021
- **Unité d'analyse** : Départements français (France métropolitaine)
- **Objectifs** :
  * expliquer les disparités départementales en santé mentale 
  * identifier les facteurs socio-économiques associés
   * mesurer l’effet de la crise de la Covid-19 sur ces écarts
- **Méthodes** : Analyse descriptive, ACP, régressions en panel
---

## Contexte du projet
Érigée en « Grande cause nationale » en 2022, la santé mentale a peu à peu gagné du terrain dans les préoccupations publiques en raison de ses effets sur la qualité de vie, l’insertion socio-professionnelle et les dépenses de santé.

Dans un contexte de progression des troubles psychiatriques, la crise sanitaire s’est imposée comme un facteur aggravant d’un phénomène hétérogènement réparti sur le territoire national.

Cette étude vise à identifier la contribution des facteurs socio-économiques dans l’explication des disparités de prévalence des pathologies et des traitements psychiatriques en France entre 2015 et 2021, tout en mesurant l’impact conjoncturel de la crise sanitaire sur la santé mentale.

## Données 
- **Sources des données** :
    - Effectif de patients par pathologie, sexe, classe d’âge et territoire (département et région) - Assurance Maladie
    - Fichiers annuels localisés (revenu, pauvreté, chômage) et Recensement de la population (âge, structure des ménages, CSP) - INSEE 
    - Statistique Annuelle des Établissements de santé -SAE - DREES
* **Années** : 2015, 2017, 2019, 2021
* **Échantillon** : 384 observations totales

### Outils utilisés 
* Excel (Power Query) : création de la base multi-sources et harmonisation des données
* R : nettoyage, statistiques descriptives, cartographie et visualisation (packages : tidyverse, ggplot2, sf, geodata)
* Stata : modélisation économétrique (régression en panel, ACP et tests de robustesse)

### Traitement des données 
* Passage d'une échelle régionale (faibles effectifs) à une échelle départementale
* Construction d'une base de données unique par fusion des sources Assurance Maladie, INSEE et DREES
* Traitement des données manquantes lié à la rupture de structure des données INSEE en 2016, par interpolation à partir des données des années 2017 et 2019 (tendance annuelle stable)
* Standardisation des variables pour permettre les comparaisons entre les territoires

### Variable dépendante
Indicateur de santé mentale départemental construit à partir : 
* des diagnostics psychiatriques (Assurance Maladie)
* de la consommation de psychotropes (hors diagnostic) 
* rapporté à la population totale (INSEE)

  
* **Avantage** :
  * Fiabilité des données médico-administratives issues des données officielles, éviction des biais liés aux enquêtes déclaratives
  * vérification de l'absence de double comptage.
* **Limite liée au périmètre de l’étude** :
  * indicateur limité aux individus enregistrés par le régime obligatoire pouvant occulter la santé réelle de la population (non prise en charge ou orientée vers des traitements alternatifs)
  
## Modèles économétriques 
* Régression en panel – Estimateur Between (BE) 
  * Permet de capter les effets des différences moyennes *entre* les départements.
  * Justifiée par de faibles variations intra-départementales sur la période étudiée.

* Régression linéaire (choc exogène Covid)
  * Analyse l’impact de la crise sanitaire sur l'indicateur de santé mentale

### Traitement de la multicolinéarité
* Séparation en deux modèles :
  * socio-démographique
  * économique et sanitaire
* ACP pour synthétiser les structures des catégories socioprofessionnelles.
  
### Diagnostic du modèle
Vérification des hypothèses classiques : 
* linéarité
* homoscédasticité
* normalité des résidus

## Résultats principaux


Des disparités significatives reposant sur une combinaison de facteurs structurels et conjoncturels :


<details>
<summary>Facteurs structurels</summary>

 
![graph](images/situation_disparite_dep_fr.png)
  * un clivage entre territoires ruraux, vieillissant et moins attractifs et les espaces urbains, plus dynamique.
  * l’âge de la population locale et le contexte économique s’impose comme les facteurs majeurs des différences localisé en santé psychiatrique.
  * isolement social : des taux plus élevés observés dans les régions abritant le plus de célibataire, contrairement aux territoires concentrant le plus de couples.
</details>


<details>
<summary>Effet conjoncturel de la Covid-19</summary>

 
![graph](images/effet_covid.png)

  * Impact aggravant du contexte de la crise sur les disparités préexistantes identifiées avec une hausse marquée des troubles et des traitements, concentrée entre 2019 et 2021.
</details>

## Codes
- script stata : [script_santé_mentale.do](./script_santé_mentale.do)
- code R (Rmarkdown) : [analyse descriptive (PDF)](./Rmarkdown(pdf)-sante-mentale-analyse-descriptive.pdf)
  
## Rapport écrit complet
**[Lire ou télécharger le rapport complet (PDF)](./Rapport_d'analyse_disparités_départementales_en_santé_mentale_N.Mounsi.pdf)**
