
library(tidyverse)
library(readxl)
library(dbplyr)


#Importation des données régionales
chemins_données<-"F:/Projet Data /Projet portfolio/Santé mentale/Dossier region"
fichier_excel<-paste0(chemins_données,"/Base de données.xlsx")

#Verification des données
Données_régionnales<-read_excel(fichier_excel,sheet = "Base de données",col_names = T )
View(Données_régionnales)

#Transformation des données

#Supressions des totaux France
Données_régionnales2<-Données_régionnales %>%
  rename(santé_mentale=`Indicateurs de santé mentale`) %>%
  filter(!grepl("Total France",Région))

#Tendance France 
tendance_france<-Données_régionnales %>%
  rename(santé_mentale=`Indicateurs de santé mentale`) %>%
  filter(grepl("Total France",Région))
str(tendance_france)
tendance_france$année <- as.numeric(tendance_france$année)
view(tendance_france)
#Moyenne francaise :
tendance_france_moy<-tendance_france %>% 
  summarise(moy_france=mean(santé_mentale, rm.na=TRUE))

#Calcul des évolutions
tendance_france <- tendance_france %>%
  mutate(santé_mentale_pct = santé_mentale * 100) %>% 
  arrange(année) %>%
  mutate(évolution_santé_mentale_base100 = santé_mentale / santé_mentale[1] * 100) %>% 
  mutate(txvar_santé_mentale=(santé_mentale/lag(santé_mentale)-1)*100) %>% 
  mutate(txvar_santé_mentale2 = ifelse(is.na(txvar_santé_mentale), 0, txvar_santé_mentale))

#Tendance graphique France
ggplot(data=tendance_france)+geom_line(mapping = aes(x=année,y=évolution_santé_mentale_base100), color="red",linewidth = 1.2)+
  geom_point(aes(x = année, y = évolution_santé_mentale_base100), color = "red", size = 2)+
  scale_x_continuous(breaks = c(2015,2017,2019,2021)) +
  coord_cartesian(ylim = c(99.5, 103))+
  labs(
    title = "Évolution des pathologies et des traitements psychiatriques en France (2015-2021)",
    subtitle = "Indice base 100 en 2015",
    x = " ",
    y = "Pathologies et traitements base 100",
    caption = "Source données: Effectif de patients par pathologie, sexe, classe d'âge et territoire - Assurance Maladie ") +
  theme_minimal()

#Résumé statistique (max dep ou region )

Interval_région_sm<-Données_régionnales2 %>% 
  arrange(santé_mentale)
group_by(Région) %>% summarise(max_santé_mentale_région=max(santé_mentale),min_santé_mentale=min(santé_mentale))

resume_Moy_region<-Données_régionnales2 %>% 
  group_by(Région) %>% 
  summarise(moy_region=mean(santé_mentale)) %>% 
  arrange(-moy_region)
View(resume_Moy_region)
names(Données_régionnales2)

#Représentation graphique carte dep : 

#Télechargement des départements français

library(sf)
library(geodata)

dep_fr<-geodata::gadm(country = "FRA",level = 2,path = tempdir())
dep_fr <- st_as_sf(dep_fr)

#Afficher la carte france
plot(st_geometry(dep_fr))
View(dep_fr)

#Importation des données departemetales
chemin_données2<-"F:/Projet Data/Projet portfolio/Santé mentale/Dossier departement"
fichier_dep<-paste0(chemin_données2,"/bdd departement.xlsx")
données_departementales<-read_excel(fichier_dep,sheet = "bdd",col_names = T)
View(données_departementales)
setdiff(dep_fr$NAME_2, données_departementales$departement)
setdiff(données_departementales$departement, dep_fr$NAME_2)

#Une incohèrence = "Deux-Sèvres"
dep_fr[grepl("Deux", dep_fr$NAME_2), ]

données_departementales$departement[données_departementales$departement == "Deux-sèvres"] <- "Deux-Sèvres"
setdiff(données_departementales$departement, dep_fr$NAME_2)

#Jointure carte et base
fr_map <- dep_fr %>%
  left_join(données_departementales, by = c("NAME_2" = "departement"))

#Construction de la carte : 

fr_map<-fr_map %>% 
  mutate(santé_psy_pct=`santé psy`*100)
mean_dep<-mean(fr_map$`santé_psy_pct`, na.rm=TRUE)

ggplot(fr_map) +
  geom_sf(aes(fill = `santé_psy_pct`), color = "white", size = 0.1) +
  scale_fill_gradient2(
    low = "#00441B",
    mid= "#fffb00",
    high = "red",
    na.value = "grey80", 
    midpoint=mean_dep)+
  labs(
    title = "Répartition moyenne des pathologies et des traitements psychiatriques\npar département (2015-2021)",
    fill = "Valeur en %",
    caption = "Source données: Effectif de patients par pathologie, sexe, classe d'âge et territoire - Assurance Maladie"
  ) +
  theme_void()

#Construction carte pour 2015 :
donnée_dep_2015<-données_departementales %>% 
  filter(Année==2015)
#Jointure  carte et base2015
fr_map2015 <- dep_fr %>%
  left_join(donnée_dep_2015, by = c("NAME_2" = "departement")) %>% 
  mutate(`santé_psy_pct`=`santé psy`*100)

#construction pour 2021
donnée_dep_2021<-données_departementales %>% 
  filter(Année==2021)
fr_map2021 <- dep_fr %>%
  left_join(donnée_dep_2021, by = c("NAME_2" = "departement")) %>% 
  mutate(`santé_psy_pct`=`santé psy`*100)

min_val <- min(c(fr_map2015$`santé_psy_pct`, fr_map2021$`santé_psy_pct`), na.rm = TRUE)
max_val <- max(c(fr_map2015$`santé_psy_pct`, fr_map2021$`santé_psy_pct`), na.rm = TRUE)
mean_val<-mean(c(fr_map2015$`santé_psy_pct`, fr_map2021$`santé_psy_pct`),na.rm = TRUE)

#ignorer les valeurs extrèmes
quant <- quantile(
  c(fr_map2015$`santé psy`, fr_map2021$`santé psy`),probs = c(0.01, 0.99),na.rm = TRUE)
min_q<- quant[1]
max_q<-quant[2]

#carte 2015 

carte_santépsy_2015<- ggplot(fr_map2015) +
  geom_sf(aes(fill = `santé_psy_pct`), color = "white", size = 0.1) +
  scale_fill_gradient2(
    low = "#00441B",      # valeur faible = vert
    mid = "#fffb00",
    high = "#97260e",       # valeur élevée = rouge
    na.value = "grey80", # pour les départements sans donnée
    midpoint = mean_val,
    limits = c(min_val,max_val)) +
  labs(
    
    title = "En 2015",
    fill = "Valeur en %"
    
  ) +
  theme_void()

#Carte 2021 :

carte_santépsy_2021<- ggplot(fr_map2021) +
  geom_sf(aes(fill = `santé_psy_pct`), color = "white", size = 0.1) +
  scale_fill_gradient2(
    low = "#00441B", # valeur faible = vert
    mid = "#fffb00",
    high = "#97260e",       # valeur élevée = rouge
    na.value = "grey80",# pour les départements sans donnée
    midpoint = mean_val,
    limits = c(min_val,max_val) ) +
  labs(
    title="En 2021",
    fill = "Valeur en %",
    caption = "Source: Effectif de patients par pathologie, sexe, classe d'âge et territoire - Assurance Maladie"
  ) +
  theme_void()

#Collage des 2 cartes 
library(patchwork)

carte_santépsy_2015+carte_santépsy_2021+
  plot_annotation(title = "Répartition des pathologies et traitements psychiatriques par département: 2015 vs 2021")

#carte des differences :
diff <- donnée_dep_2021 %>%
  select(departement, valeur2021 = `santé psy`) %>%
  left_join(donnée_dep_2015 %>% select(departement, valeur2015 = `santé psy`),
            by = "departement") %>%
  mutate(diff = valeur2021 - valeur2015, diff_pct=100 * diff / valeur2015)

#Carte des difference 2019 :
données_dep_2019<-données_departementales %>% 
  filter(Année==2019)
diff2<-donnée_dep_2021 %>% 
  select(departement,valeur2021=`santé psy`) %>% 
  left_join(données_dep_2019 %>% select(departement,valeur2019=`santé psy`),
            by="departement") %>% 
  mutate(diff2=valeur2021-valeur2019,diff_pct2=100*diff2/valeur2019)

#Vérification des correspondances :
setdiff(dep_fr$NAME_2, diff$departement) #---> ok

# carte de difference :
fr_map_diff <- dep_fr %>%
  left_join(diff, by = c("NAME_2" = "departement"))
ggplot(fr_map_diff) +
  geom_sf(aes(fill = diff_pct), color = "white", size = 0.1) +
  scale_fill_gradient2(
    low = "#006837",   # baisse = vert
    mid = " White",     # pas de changement = blanc
    high = "#B10026",  # hausse = rouge
    midpoint = 0,      # zéro = pas de changement
    na.value = "grey80",
    
    name = "Taux de variation en %"
  ) +
  labs(
    title = "Évolution des pathologies et des traitements psychiatriques par département",
    subtitle = "2015 vs 2021",
    caption = "Source données: Effectif de patients par pathologie, sexe, classe d'âge et territoire -Assurance Maladie") +
  theme_void()

#Carte des differences 
fr_map_diff2<-dep_fr %>% 
  left_join(diff2,by=c("NAME_2"="departement"))

ggplot(fr_map_diff2) +
  geom_sf(aes(fill = diff_pct2), color = "white", size = 0.1) +
  scale_fill_gradient2(
    low = "#006837",   # baisse = vert
    mid = " White",     # pas de changement = blanc
    high = "#B10026",  # hausse = rouge
    midpoint = 0,      # zéro = pas de changement
    na.value = "grey80",
    
    name = "Taux de variation en %"
  ) +
  labs(
    title = "Évolution des pathologies et des traitements psychiatriques par département",
    subtitle = "2019 vs 2021",
    caption = "Source données: Effectif de patients par pathologie, sexe, classe d'âge et territoire -Assurance Maladie") +
  theme_void()

#Facteurs explicatifs socio-démographiques

#Agriculteurs et santé mentale  :

#Données santé et agriculteurs : du format large au format long

df_long_regionnal <- Données_régionnales2 %>%
  pivot_longer(
    cols = c(`Agriculteurs`,`santé_mentale`),
    names_to = "indicateur",
    values_to = "valeur")

#Les valeurs sont tres differentes on standardise pour que les valeurs soient comprise entre  0 et 100

df_long_regionnal <- df_long_regionnal %>%
  group_by(indicateur) %>%
  mutate(valeur_norm =scales::rescale(valeur, to = c(0, 100))) %>%
  arrange(valeur_norm) %>% 
  ungroup()

#Renommer la legende de l'indicateur :
df_long_regionnal <- df_long_regionnal %>%
  mutate(indicateur = case_when(
    indicateur %in% c("santé_mentale", "sante_mentale") ~ "Pathologies et traitements psychiatriques",
    indicateur == "Agriculteurs" ~ "Agriculteurs",
    TRUE ~ indicateur 
  ))

#Graphique en bar : Proportion d'agriculteurs et pathologie psy par region 
ggplot(df_long_regionnal, aes(x=fct_reorder(`Région`, valeur_norm),y = valeur_norm, fill=indicateur))+geom_bar(stat="identity",position="dodge")+
  labs(
    title = "Part d’agriculteurs et indicateur de santé mentale par région",
    x = ' ',
    y = "Taux normalisé",
    fill = " ",
    caption="Source: Données INSEE et Assurance maladie" )+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#taux de chomage 

#Pivoter en format long

df_long_regionnal2<-Données_régionnales2 %>%
  pivot_longer(
    cols = c(`Taux de chomage`,`santé_mentale`),
    names_to = "indicateur",
    values_to = "valeur")

#Standardiser :
df_long_regionnal2 <- df_long_regionnal2 %>%
  group_by(indicateur) %>%
  mutate(valeur_norm =scales::rescale(valeur, to = c(0, 100))) %>%
  arrange(valeur_norm) %>% 
  ungroup()

#Renommer la légende de l'indicateur :
df_long_regionnal2 <- df_long_regionnal2 %>%
  mutate(indicateur = case_when(
    indicateur %in% c("santé_mentale", "sante_mentale") ~ "Pathologies et traitements psychiatriques",
    indicateur == "Taux de chomage" ~ "Taux de chomage",
    TRUE ~ indicateur  # garde toutes les autres valeurs inchangées
  ))

#Graphique : Taux de chomage et pathologies psychiatrique par région :
ggplot(df_long_regionnal2, aes(x=fct_reorder(`Région`, valeur_norm),y = valeur_norm, fill=indicateur))+geom_bar(stat="identity",position="dodge")+
  labs(
    title = "Taux de chomage et indicateur de santé mentale par région",
    x = ' ',
    y = "Taux normalisé",
    fill = " ",
    caption="Source: Données INSEE et Assurance maladie" )+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#Santé mentale et Femmes : 
reg_fr<-geodata::gadm(country = "FRA",level = 1,path = tempdir())
reg_fr <- st_as_sf(reg_fr)

setdiff(Données_régionnales2$Région, reg_fr$NAME_1)

#Jointure des données avec la carte :
fr_map_reg <- reg_fr %>%
  left_join(Données_régionnales2, by = c("NAME_1" = "Région"))
#Carte femme :

ggplot(fr_map) +
  geom_sf(aes(fill = `pop femme`), color = "white", size = 0.1) +
  scale_fill_gradient(
    low = "green",      # valeur faible = vert
    high = "red",       # valeur élevée = rouge
    na.value = "grey80" # pour les départements sans donnée
  ) +
  labs(
    title = "Population féminine par région",
    fill = "Valeur"
  ) +
  theme_void()

#nuage de points (variables explicatives)

#Socio_deographique :

#composition du foyer :

couple_avec_enfant<- ggplot(données_departementales)+geom_point(aes(x = `Couple avec enfants`, y =`santé psy`))+
  geom_smooth(aes(x = `Couple avec enfants`, y = `santé psy`), method = "lm")+
  labs( 
    y="Pathologies psychiatriques",
    x="Couples avec enfants")

couple_sans_enfant<-ggplot(données_departementales)+geom_point(aes(x = `Couple sans enfant`, y =`santé psy`))+
  geom_smooth(aes(x = `Couple sans enfant`, y = `santé psy`), method = "lm")+
  labs( 
    y="Pathologies psychiatriques",
    x="Couples sans enfant"
  )


#Avec enfants vs sans enfants :

library(patchwork)
couple_avec_enfant+couple_sans_enfant+
  plot_annotation(title = "Relation entre santé mentale et composition familiale")

#Famille mono

ggplot(données_departementales)+geom_point(aes(x = `Familles monoparentales`, y =`santé psy`))+
  geom_smooth(aes(x = `Familles monoparentales`, y = `santé psy`), method = "lm")+
  labs(title = "Corrélation entre nombre de familles monoparentales et indicateur de santé psychiatrique",
       y='Pathologies psychiatriques',
       caption = "Source: Données de l'INSEE et Assurance maladie")


#Isolement 

#Statut célibataire :

ggplot(données_departementales)+geom_point(aes(x = `Statut célibataire`, y =`santé psy`))+
  geom_smooth(aes(x = `Statut célibataire`, y = `santé psy`), method = "lm")+
  labs(title = "Relation entre nombre de célibataires et indicateur de santé mentale",
       x="Nombre de célibataires par département",
       y='Indicateur de santé mentale',
       caption = "Source: Données de l'INSEE et Assurance maladie")


#Homme seul vs femme seule :
ggplot(données_departementales)+geom_point(aes(x = `Homme seul`, y =`santé psy`),color="blue")+
  geom_smooth(aes(x = `Homme seul`, y = `santé psy`), method = "lm", color="blue")+
  geom_point(aes(x = `Femme seule`, y =`santé psy`),color="red")+
  geom_smooth(aes(x = `Femme seule`, y = `santé psy`), method = "lm", color="red")+
  labs(title="Hommes seules vs femmes seules et maladies psychiatriques",
       x="Personnes seules par genre",
       y="Pathologies psychatirques",
       caption = "Source: Données de l'INSEE et Assurance maladie"
  )

ggplot(données_departementales) +
  geom_point(aes(x = `Homme seul`, y = `santé psy`, color = "Hommes")) +
  geom_smooth(aes(x = `Homme seul`, y = `santé psy`, color = "Hommes"), method = "lm") +
  
  geom_point(aes(x = `Femme seule`, y = `santé psy`, color = "Femmes")) +
  geom_smooth(aes(x = `Femme seule`, y = `santé psy`, color = "Femmes"), method = "lm") +
  
  scale_color_manual(
    name = "Genre",
    values = c("Hommes" = "blue", "Femmes" = "red")
  ) +
  
  labs(
    title = "Corrélation entre le genre et les maladies psychiatriques",
    x = "Personnes seules par genre",
    y = "Pathologies psychiatriques",
    caption = "Source : Données INSEE et Assurance maladie"
  )

#Statut veuf : 
ggplot(données_departementales)+geom_point(aes(x = `Statut veuf`, y =`santé psy`))+
  geom_smooth(aes(x = `Statut veuf`, y = `santé psy`), method = "lm")+
  labs(
    title="Relation entre veuvage et indicateur de santé mentale",
    y="Indicateur de santé mentale",
    x="Nombre de veufs par département",
    caption = "Source : Données INSEE et Assurance maladie"
  )

#Age ;

#Age moyen
ggplot(données_departementales)+geom_point(aes(x = `Age moyen`, y =`santé psy`))+
  geom_smooth(aes(x = `Age moyen`, y = `santé psy`), method = "lm")+
  labs(title="Relation entre age moyen départemental et l'indicateur de santé mentale",
       y="Indicateur de santé mentale",
       x="Age moyen par département",
       caption = "Source: Données de l'INSEE et Assurance maladie"
  )

#CSP :

#Cadres

ggplot(données_departementales)+geom_point(aes(x = `cadre`, y =`santé psy`))+
  geom_smooth(aes(x = `cadre`, y = `santé psy`), method = "lm")+
  labs(title="Corrélation entre nombre de cadres et maladies psychiatriques",
       y="Pthologies psychiatriques",
       x="Nombre de cadres par département",
       caption = "Source: Données de l'INSEE et Assurance maladie"
  )

#Ouvriers :

ggplot(données_departementales)+geom_point(aes(x = `ouvriers`, y =`santé psy`))+
  geom_smooth(aes(x = `ouvriers`, y = `santé psy`), method = "lm")+
  labs(title="Corrélation entre nombre d'ouvriers et maladies psychiatriques",
       y="Pthologies psychiatriques",
       x="Nombre d'ouvriers par département",
       caption = "Source: Données de l'INSEE et Assurance maladie"
  )


#Statut divorcé :

ggplot(données_departementales)+geom_point(aes(x = `Statut divorcé`, y =`santé psy`))+
  geom_smooth(aes(x = `Statut divorcé`, y = `santé psy`), method = "lm")+
  labs(title="Corrélation entre nombre de divorcés et maladies psychiatriques",
       y="Pthologies psychiatriques",
       x="Nombre de divorcés par département",
       caption = "Source: Données de l'INSEE et Assurance maladie"
  )


#Isolement (carte)

#Moyenne :
fr_map<-fr_map %>% 
  mutate(`Personne_seul_pct`=`Personne seul`*100)

mean_val2<-mean(fr_map$`Personne_seul_pct`,na.rm = TRUE)
min_val2<-min(fr_map$`Personne_seul_pct`,na.rm = T)
max_val2<-max(fr_map$`Personne_seul_pct`,na.rm = T)
ggplot(fr_map) +geom_sf(aes(fill = `Personne_seul_pct`), color = "white", size = 0.1) +
  scale_fill_gradient2(
    low = "#00441B",      # valeur faible = vert
    mid = "#fffb00",
    high = "#97260e",       # valeur élevée = rouge, # pour les départements sans donnée
    midpoint = mean_val2,
    limits = c(min_val2,max_val2)) +
  labs(
    
    title = "Répartition moyenne des personnes vivant seules par département",
    fill = "Valeur en %",
    caption="Source données : Recensement de la population - INSEE"
  ) +
  theme_void()



#Densité médicale (carte)

#Moyenne :
mean_val3<-mean(fr_map$`Densité psychiatrique (pour 100 000)`,na.rm = TRUE)
min_val3<-min(fr_map$`Densité psychiatrique (pour 100 000)`,na.rm = TRUE)
max_val3<-max(fr_map$`Densité psychiatrique (pour 100 000)`,na.rm = TRUE)


ggplot(fr_map) +geom_sf(aes(fill = `Densité psychiatrique (pour 100 000)`), color = "white", size = 0.1) +
  scale_fill_gradient2(
    low = "#00441B",      # valeur faible = vert
    mid = "#fffb00",
    high = "#97260e",       # valeur élevée = ge, # pour les départements sans donnée
    midpoint = mean_val3,
    limits = c(min_val3,max_val3)) +
  labs(
    
    title = "Densité des structures de prise en charge psychiatrique pour 100 000 habitants par département",
    fill = "Pour 100 000 habitants",
    caption ="Source données:  Densité de lits et de structures de prise en charge en psychiatrie (données annuelles) - DREES"
  ) +
  theme_void()

#évoltuion de la densité médicale 2019 vs 2021
evolution_med<-données_dep_2019 %>% 
  select(departement, densite_2019=`Densité psychiatrique (pour 100 000)`) %>% 
  left_join(donnée_dep_2021 %>% select(departement,densite_2021=`Densité psychiatrique (pour 100 000)`),
            by="departement") %>% 
  mutate(diff_densite=densite_2021-densite_2019, var_densite=diff_densite*100/densite_2019)


fr_map_evol_med <- dep_fr %>%
  left_join(evolution_med, by = c("NAME_2" = "departement"))

#Carte : évolution de la densité entre 2019 et 2021
ggplot(fr_map_evol_med) +
  geom_sf(aes(fill = var_densite), color = "white", size = 0.1) +
  scale_fill_gradient2(
    low = "#006837",   # baisse = vert
    mid = " White",     # pas de changement = blanc
    high = "#B10026",  # hausse = rouge
    midpoint = 0,      # zéro = pas de changement
    na.value = "grey80",
    
    name = "Taux de variation en %"
  ) +
  labs(
    title = "Évolution de la densité des structures de prise en charge psychiatrique par département (2019-2021)",
    caption = "Source données: Densité de lits et de structures de prise en charge en psychiatrie (données annuelles) - DREES ") +
  theme_void()

#Evolution densité 2015-2021
evolution_med_2015<-donnée_dep_2015 %>% 
  select(departement, densite_2015=`Densité psychiatrique (pour 100 000)`) %>% 
  left_join(donnée_dep_2021 %>% select(departement,densite_2021=`Densité psychiatrique (pour 100 000)`),
            by="departement") %>% 
  mutate(diff_densite2=densite_2021-densite_2015, var_densite2=100*(diff_densite2/densite_2015))
view(evolution_med_2015)

fr_map_evol_med2<-dep_fr %>% 
  left_join(evolution_med_2015,by=c("NAME_2"="departement"))

ggplot(fr_map_evol_med2)+
  geom_sf(aes(fill=var_densite2), color="white", size=0.1)+
  scale_fill_gradient2(
    low = "#006837",
    mid = "white",
    high= "#B10026",
    midpoint = 0,
    na.value="grey80",
    name="Taux de variation en %")+
  labs(title="Evolution de la densité psychiatrique par département",
       subtitle = "2015 vs 2021",
       caption="Source données: Densité de lits et de structures de prise en charge en psychiatrie (données annuelles) - DREES ") +
  theme_void()
