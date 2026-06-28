******************************************************************************************************************************************************************************
****************************************************Analyse économétrique des disparités départementales en santé mentale*****************************************************
******************************************************************************************************************************************************************************


***Importation du fichhier excel****

import excel "F:/Projet Data /Projet portfolio/Santé mentale/Dossier departement/bdd departement.xlsx", sheet("bdd") firstrow clear
save "F:/Projet Data /Projet portfolio/Santé mentale/BddSantémentaledep.dta", replace

****Chargement des données*****
cd "F:/Projet Data/Projet portfolio/Santé mentale" 
use BddSantémentaledep , clear

*************************************************************************************************************
**************************************1.Préparation des données**********************************************
*************************************************************************************************************

**Identification des teritoires**
rename Densitépsychiatriquepour100 densitémed
rename  Maladieschroniqueregion autremaladie

*-La modalité "Corse" non numérique: on crée une nouvelle variable numérique pour coder les départements et les régions (id_dep et id_region)-*
 
encode Codedepartement, gen (id_dep)
tab id_dep
label list

**Code region**
encode Région, gen(id_region)

**** Analyse par composante principale pour  palier la colinéarité dans les CSP : Création d'un indice composite de catégorie socio-professionnelle ***
pca Agriculteurs cadre ouvriers employés profint
predict csp_index

*-La composante 1 explique plus de 50% de la variance totale: on la retient pour creer un indicateur de catégorie socio-professionnelle (plus il est elevé plus la categorie est favorsiée)*

pca Agriculteurs cadre ouvriers employés profint
matrix list e(Ev)

pca Agriculteurs cadre ouvriers employés

**********************************************************************************************************************
********************************2.Analyse éxploratoire pré-modelisation***********************************************
**********************************************************************************************************************

****A.Analyse à l'échelle régionale***

*Correlation entre indicateur de santé mentale et les variables indépendantes*

pwcorr santépsy densitémed , sig
pwcorr santépsy Tauxdechomage , sig
pwcorr santépsy tauxdepauvreté , sig
pwcorr santépsy Agriculteurs , sig
pwcorr santépsy cadre , sig
pwcorr santépsy popfemme , sig
pwcorr santépsy Statutveuf , sig
pwcorr santépsy Statutdivorcé , sig
pwcorr santépsy Couplesansenfant , sig
pwcorr santépsy Coupleavecenfants , sig
pwcorr santépsy Famillesmonoparentales , sig
pwcorr santépsy autremaladie , sig
pwcorr santépsy Année , sig
pwcorr santépsy Agemoyen , sig
pwcorr santépsy Personneseul , sig

*Evolution de l'indicateur de santé mentale par année* 
preserve 
collapse (mean) santépsy , by(Année)
scatter santépsy Année , connect(line)
restore 

*Analyse de variance (ANOVA) des différences de moyennes de l'indicateur de santé mentale selon la région *
anova santépsy id_region
*-> Le test ANOVA indique une statistiquement significative des moyennes de l'indicateur par région (p-value <0.05 )

*Comparaison des moyennes régionnales*
pwcompare id_region, effects mcompare(tukey)

********************************************************************************************************************************************
***********************************************3.Modélisation statistique sur données de panel (modèles 1 et 2)*****************************
********************************************************************************************************************************************


***Etapes de l'analyse en panel ***

**Etape 1 : Déclarer le panel**

xtset id_dep Année

* Etape 2 : Recherche du modèle : effets fixes, effets aléatoires ou estimateur between*

*Test de Hausman pour le choix du modèle *

xtreg santépsy Agemoyen Agriculteurs cadre Personneseul Statutveuf Statutdivorcé Couplesansenfant Coupleavecenfants Famillesmonoparentales densitémed autremaladie,fe
estimates store FE

xtreg santépsy Agemoyen Agriculteurs cadre Personneseul Statutveuf Statutdivorcé Couplesansenfant Coupleavecenfants Famillesmonoparentales densitémed autremaladie,re
estimates store RE
hausman FE RE

*->Résultat du test : non-respect des hypothèses asymptotiques du test qui ne peut pas être interprété *
*-> Les variables départementales varient très peu sur le période, une analyse intra-départementale est peu pertinente au regard de l'objectif de l'étude*
*-> L'estimateur between est retenu car il permet d'analyser les differences moyennes entre départements sur le période*

*Etape 3 : Construction des modèles*

**Modèle 1 :  Strucutre medico-économique départementale et santé mentale *
xtset id_dep Année
xtreg santépsy autremaladie Tauxdechomage tauxdepauvreté densitémed Agriculteurs Agemoyen, be

*Modèle 2 Structure socio-démorgaphique départementale et santé mentale*
xtset id_dep Année
xtreg santépsy popfemme Statutveuf Coupleavecenfants Personneseul Famillesmonoparentales csp_index, be

*Pour éviter une redondance de l'information entre le veuvage et la variable "personne seule", on introduit le statut "célibataire"*
xtset id_dep Année
xtreg santépsy popfemme Statutveuf Statutcélibataire Coupleavecenfants Famillesmonoparentales csp_index, be

*************************************************************************************************************************************************
*******************4. Régression multivariée : Effet de la crise du COVID 19 sur la santé mentale (modèle 3) ************************************
*************************************************************************************************************************************************

*Etape 1 : Création du "choc covid"
gen covid21 = (Année==2021)
*->Cette variable vaut 1 pour l'année 2021 et 0 pour les année antérieures à la crise : permet de capter l'effet spécifique de la crise par rapport aux autres années "post-covid"*

*Etape 2 : Construction du modèle*
reg santépsy covid21 autremaladie  densitémed Agriculteurs popfemme Statutveuf Statutcélibataire Coupleavecenfants Famillesmonoparentales csp_index

*->Ce modèle permet d'estimer l'effet isolé du choc associé au covid sur la santé mentale tout en controlant les facteurs potentiellement influents ( Indicateurs médicaux,structure socio-démorgraphique départementale)

*Etape 3 : Vérification des hypothèses du modèle de régression linéaire*

*Analyse des résidus*

reg reg santépsy covid21 autremaladie  densitémed Agriculteurs popfemme Statutveuf Statutcélibataire Coupleavecenfants Famillesmonoparentales csp_index 
predict yhat, xb      
predict resid, resid    
scatter resid yhat 
*->Les residus sont repartis aléatoirement autour de 0: linearité et homodescité plausible*

*Residuals vs Fitted values plot*
rvfplot
rvfplot, yline(0)

*test de Breusch-Pagan : verification de l'hypothèse d'homoscédasticité*
reg reg santépsy covid21 autremaladie  densitémed Agriculteurs popfemme Statutveuf Statutcélibataire Coupleavecenfants Famillesmonoparentales csp_index 
hettest
*-> Problème hétéroscédasticité identifié

*problème hétéroscédasticité : Modèle estimé avec erreurs standards robustes *
reg reg santépsy covid21 autremaladie  densitémed Agriculteurs popfemme Statutveuf Statutcélibataire Coupleavecenfants Famillesmonoparentales csp_index  , vce(robust)
 


