rm(list = ls())

library(readr)
library(dplyr)
library(ggplot2)
library(tidyverse)

# Prétraitement des données
data <- read.csv("data/student_math_clean.csv")

epu_data <- data %>% select(-student_id)
epu_data <- epu_data %>% rename(school_choice = school_choice_reason,
                                extra_classes = extra_paid_classes)

# Analyse univariée

# Affichons le nombre de lignes et colonnes, type de chaque variable
str(epu_data)

# Vérifier les NA pour chaque variable 
sum(is.na(epu_data))

# Répartition des élèves par type d'école 
# 88,4 % des élèves vont au lycée GP, et le reste va à MS (11,6 % à MS).
# S'il y a 1000 élèves, 884 vont à l'école de GP et 116 à la MS

school_data <- epu_data %>% count(school) %>% mutate(pct = n / sum(n) * 100)
ggplot(school_data, aes(x = school, y = pct, fill = school))+ 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  scale_fill_manual(values = c("red", "green")) + 
  labs(title = "Répartition des élèves par école (%)", 
       x = "École", y = "Pourcentage", fill = "École") + 
  theme_minimal()

# Répartition des élèves par genre (%)
# Dans les deux lycées (GP&MS), 52,7% des élèves sont des femmes 
# contre 47,3% pour les hommes. S'il y a 1000 élèves, 
# cela représente 527 filles et 473 garçons. 
# On observe une légère surreprésentation féminine, avec un écart de 5,4 points 
# de pourcentage en faveur des femmes

sex_data <- epu_data %>% count(sex) %>% mutate(pct = n / sum(n) * 100)
ggplot(sex_data, aes(x = sex, y = pct, fill = sex)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  scale_fill_manual(values = c("red", "green")) + 
  labs(title = "Répartition des élèves par genre (%)", 
       x = "Genre", y = "Pourcentage") + 
  theme_minimal()


# Répartition des élèves par âge
# Dans les deux lycées, la majorité des élèves ont entre 16 et 17 ans, 
# représentant respectivement 26,3% et 24,8% de l'effectif total. 
# Les élèves de 15 ans et 18 ans sont également bien représentés avec 20,8% chacun. 
# Seuls 6,1% des élèves ont 19 ans ou plus. 
# S'il y a 1000 élèves, cela représente 263 élèves de 16 ans, 248 de 17 ans, 
# 208 de 15 ans, 208 de 18 ans et 61 de 19 ans. 
# On observe ainsi une concentration des âges autour de 16-17 ans, 
# typique d'une population lycéenne.

age_data <- epu_data %>% count(age) %>% mutate(pct = n / sum(n) * 100)
ggplot(age_data, aes(x = factor(age), y = pct, fill = factor(age))) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5, size = 3) + 
  labs(title = "Répartition des élèves par âge (%)", x = "Âge", 
       y = "Pourcentage", fill = "Âge") + 
  theme_minimal()

# Répartition des élèves par type d'adresse
# Dans les deux lycées, 77,7% des élèves proviennent du milieu rural 
# contre 22,3% du milieu urbain. 
# S'il y a 1000 élèves, cela représente 777 élèves de zones rurales et 
# 223 élèves de zones urbaines. 
# On observe une forte surreprésentation des élèves issus du milieu rural, 
# avec un écart de 55,4 points de pourcentage en faveur des zones rurales. 
# Cette disparité significative indique que la majorité de la population scolaire 
# provient de régions non urbaines.

address_data <- epu_data %>% count(address_type) %>% mutate(pct = n / sum(n) * 100)
ggplot(address_data, aes(x = address_type, y = pct, fill = address_type)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  scale_fill_manual(values = c("red", "green")) + 
  labs(title = "Répartition des élèves par type d'adresse (%)", 
       x = "Type d'adresse", y = "Pourcentage", fill = "Adresse") + 
  theme_minimal()

# Répartition des élèves par taille de famille
# Dans les deux lycées, 71,1% des élèves proviennent de familles 
# de plus de 3 personnes contre 28,9% de familles de 3 personnes ou moins. 
# S'il y a 1000 élèves, cela représente 711 élèves issus de grandes familles et 
# 289 élèves issus de petites familles. 
# On observe une forte surreprésentation des élèves provenant de familles nombreuses, 
# avec un écart de 42,2 points de pourcentage en faveur des familles 
# de plus de 3 personnes. 
# Cette disparité indique que la majorité de la population scolaire est issue 
# de structures familiales élargies.

family_data <- epu_data %>% count(family_size) %>% mutate(pct = n / sum(n) * 100)
ggplot(family_data, aes(x = family_size, y = pct, fill = family_size)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  scale_fill_manual(values = c("red", "green")) + 
  labs(title = "Répartition des élèves par taille de famille (%)", 
       x = "Taille de famille", y = "Pourcentage") + 
  theme_minimal()

# Répartition des élèves par statut parental
# Dans les deux lycées, 89,6% des élèves proviennent de familles 
# dont les parents vivent ensemble contre 10,4% issus de parents séparés. 
# S'il y a 1000 élèves, cela représente 896 élèves de parents vivant ensemble 
# et 104 élèves de parents séparés. 
# On observe une très forte surreprésentation des élèves dont les parents cohabitent, 
# avec un écart de 79,2 points de pourcentage en faveur des familles intactes. 
# Cette disparité significative indique que la grande majorité 
# de la population scolaire provient de foyers où les parents vivent ensemble.

parent_data <- epu_data %>% count(parent_status) %>% mutate(pct = n / sum(n) * 100)
ggplot(parent_data, aes(x = parent_status, y = pct, fill = parent_status)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  scale_fill_manual(values = c("red", "green")) + 
  labs(title = "Répartition des élèves par statut parental (%)", 
       x = "Statut parental", y = "Pourcentage") + 
  theme_minimal()

# Répartition des élèves par niveau d'éducation de la mère
# Dans les deux lycées, 33,2% des élèves ont une mère ayant suivi 
# un enseignement supérieur, 25,1% un enseignement secondaire, 
# 26,1% un enseignement primaire (5ème à 9ème grade) et 
# 14,9% un enseignement primaire (4ème grade). 
# S'il y a 1000 élèves, cela représente 332 élèves dont la mère a 
# une formation supérieure, 251 élèves avec une mère ayant un diplôme secondaire, 
# 261 élèves avec une mère ayant suivi l'enseignement primaire (5-9ème grade) 
# et 149 élèves avec une mère ayant seulement le niveau primaire (4ème grade). 
# On observe que le capital culturel familial est relativement diversifié, 
# avec une légère surreprésentation des mères ayant accès à l'enseignement supérieur 
# (33,2%), ce qui peut être un facteur favorisant la réussite scolaire des élèves.

mother_data <- epu_data %>% count(mother_education) %>% mutate(pct = n / sum(n) * 100)
ggplot(mother_data, 
       aes(x = factor(mother_education,
                      levels = c("none", "primary education (4th grade)",
                                 "5th to 9th grade", "secondary education",
                                 "higher education")), y = pct, 
           fill = mother_education)) + geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5, size = 3) + 
  labs(title = "Répartition des élèves par niveau d'éducation de la mère (%)", 
       x = "Niveau d'éducation", y = "Pourcentage", fill = "Éducation") + 
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Répartition des élèves par niveau d'éducation du père
# Dans les deux lycées, 24,3% des élèves ont un père ayant suivi 
# un enseignement supérieur, 25,3% un enseignement secondaire, 
# 29,1% un enseignement primaire (5ème à 9ème grade) et 20,8% un enseignement 
# primaire (4ème grade). 
# S'il y a 1000 élèves, cela représente 243 élèves dont le père a 
# une formation supérieure, 253 élèves avec un père ayant un diplôme secondaire, 
# 291 élèves avec un père ayant suivi l'enseignement primaire (5-9ème grade) et 
# 208 élèves avec un père ayant seulement le niveau primaire (4ème grade). 
# On observe que le capital culturel paternel est plus diversifié et moins élevé 
# comparé aux mères, avec une plus forte concentration au niveau primaire 
# (5-9ème grade : 29,1%). Cette distribution suggère des inégalités de 
# qualification entre les parents, avec les pères ayant en moyenne un niveau 
# d'éducation légèrement inférieur aux mères.

father_data <- epu_data %>% count(father_education) %>% mutate(pct = n / sum(n) * 100)
ggplot(father_data, aes(x = factor(father_education, 
                                   levels = c("none", "primary education (4th grade)",
                                              "5th to 9th grade", "secondary education", 
                                              "higher education")), y = pct, 
                        fill = father_education)) + geom_bar(stat = "identity", 
                                                             width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5, size = 3) + 
  labs(title = "Répartition des élèves par niveau d'éducation du père (%)", 
       x = "Niveau d'éducation", y = "Pourcentage", fill = "Éducation") + 
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Répartition des élèves par profession de la mère
# Dans les deux lycées, 35,7% des élèves ont une mère exerçant une profession autre, 
# 26,1% dans le secteur des services, 14,7% comme enseignante, 
# 14,9% sans emploi (à la maison) et 8,6% dans le secteur de la santé. 
# S'il y a 1000 élèves, cela représente 357 élèves dont la mère exerce une 
# profession autre, 261 élèves avec une mère dans les services, 147 élèves 
# avec une mère enseignante, 149 élèves avec une mère sans emploi et 86 élèves 
# avec une mère dans la santé. 
# On observe que la majorité des mères exercent des professions variées, 
# avec une forte concentration dans le secteur « autre » (35,7%) et services (26,1%). 
# Seules 14,7% des mères sont enseignantes, ce qui montre une faible représentation 
# des professions qualifiées dans cette variable. Cette distribution met 
# en évidence une certaine diversité socioprofessionnelle des mères, 
# bien que dominée par des secteurs d'activité moins qualifiés.

mother_job_data <- epu_data %>% count(mother_job) %>% mutate(pct = n / sum(n) * 100)
ggplot(mother_job_data, aes(x = mother_job, y = pct, fill = mother_job)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5, size = 3) + 
  labs(title = "Répartition des élèves par profession de la mère (%)", 
       x = "Profession", y = "Pourcentage", fill = "Profession") + 
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Répartition des élèves par profession du père
# Dans les deux lycées, 54,9% des élèves ont un père exerçant une profession 
# **autre**, 28,1% dans le secteur des services, 7,3% comme enseignant, 
# 5,1% sans emploi (à la maison) et 4,6% dans le secteur de la santé. 
# S'il y a 1000 élèves, cela représente **549 élèves** dont le père exerce 
# une profession autre, **281 élèves** avec un père dans les services, 
# **73 élèves** avec un père enseignant, **51 élèves** avec un père sans emploi 
# et **46 élèves** avec un père dans la santé. On observe que la très grande 
# majorité des pères exercent des professions classées « autre » (54,9%), 
# suivi du secteur services (28,1%). Seuls **7,3%** des pères sont enseignants, 
# ce qui montre une représentation encore plus faible des professions qualifiées 
# que chez les mères. Cette distribution révèle une concentration marquée 
# dans le secteur « autre », suggérant une population paternelle principalement 
# composée de professions peu qualifiées ou non spécifiées.

father_job_data <- epu_data %>% count(father_job) %>% mutate(pct = n / sum(n) * 100)
ggplot(father_job_data, aes(x = father_job, y = pct, fill = father_job)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5, size = 3) + 
  labs(title = "Répartition des élèves par profession du père (%)", 
       x = "Profession", y = "Pourcentage", fill = "Profession") + 
  theme_minimal() + theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Répartition des élèves par choix d'école
# Dans les deux lycées, 26,6% des élèves choisissent leur école sur la base 
# de la réputation, 9,1% sur d'autres critères, 36,7% sur les cours offerts 
# et 27,6% sur la proximité du domicile . 
# S'il y a 1000 élèves, cela représente **266 élèves** choisissant selon la 
# réputation, **91 élèves** selon d'autres critères, **367 élèves** selon 
# les cours et **276 élèves** selon la proximité du domicile. 
# On observe que le critère de **sélection des cours** est le plus déterminant 
# (36,7%), suivi de près par la **proximité du domicile** (27,6%) et 
# la **réputation de l'école** (26,6%). Seuls **9,1%** des élèves basent leur 
# choix sur d'autres critères. Cette distribution révèle que les élèves 
# privilégient principalement l'offre pédagogique et la localisation géographique 
# dans leur choix d'école, reflétant des préoccupations pratiques et académiques.

school_choice_data <- epu_data %>% count(school_choice) %>% 
  mutate(pct = n / sum(n) * 100)
ggplot(school_choice_data, aes(x = school_choice, y = pct, fill = school_choice)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  labs(title = "Répartition des élèves par choix d'école (%)", 
       x = "Choix d'école", y = "Pourcentage") + 
  theme_minimal()

# Répartition des élèves par tuteur
# Dans les deux lycées, **69,1%** des élèves ont pour tuteur principal 
# leur **mère**, **22,8%** leur **père** et **8,1%** un **autre tuteur**. 
# S'il y a 1000 élèves, cela représente **691 élèves** ayant leur mère 
# comme tutrice, **228 élèves** ayant leur père comme tuteur et 
# **81 élèves** ayant un autre tuteur. 
# On observe une très forte prédominance des mères dans l'accompagnement 
# scolaire des élèves, avec un écart de **46,3 points de pourcentage** 
# par rapport aux pères. Cette distribution révèle le rôle central des mères 
# dans le suivi éducatif des enfants, reflétant potentiellement des dynamiques 
# familiales traditionnelles où les mères assument davantage la responsabilité 
# de l'éducation.

guardian_data <- epu_data %>% count(guardian) %>% mutate(pct = n / sum(n) * 100)
ggplot(guardian_data, aes(x = guardian, y = pct, fill = guardian)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  labs(title = "Répartition des élèves par tuteur (%)", 
       x = "Tuteur", y = "Pourcentage", fill = "Tuteur") + 
  theme_minimal()

# Répartition des élèves par temps de trajet
# Dans les deux lycées, 65,1% des élèves ont un temps de trajet 
# **inférieur à 15 minutes**, 27,1% entre **15 et 30 minutes**, 
# 5,8% entre **30 et 60 minutes** et 2,0% **supérieur à 60 minutes**. 
# S'il y a 1000 élèves, cela représente **651 élèves** avec un trajet court (<15 min), 
# 271 élèves avec un trajet modéré (15-30 min), **58 élèves** avec un trajet 
# moyen (30-60 min) et **20 élèves** avec un trajet long (>60 min). 
# On observe une très forte concentration des élèves avec un temps de trajet court, 
# puisque **92,2%** des élèves mettent moins de 30 minutes pour se rendre à l'école. 
# Cette distribution suggère une bonne accessibilité géographique des établissements 
# scolaires, limitant ainsi l'impact du temps de transport sur la fatigue et la 
# disponibilité des élèves pour leurs études. Seule une minorité d'élèves (**7,8%**) 
# doit consacrer plus de 30 minutes à leurs trajets, ce qui favorise une meilleure 
# concentration et engagement académique.

travel_data <- epu_data %>% count(travel_time) %>% mutate(pct = n / sum(n) * 100)
ggplot(travel_data, aes(x = factor(travel_time, levels = c("<15 min", "15-30 min", 
                                                           "30-60 min", ">60 min")), 
                        y = pct, fill = travel_time)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  labs(title = "Répartition des élèves par temps de trajet (%)", 
       x = "Temps de trajet", y = "Pourcentage", fill = "Temps") + 
  theme_minimal()

# Répartition des élèves par temps d'étude 
# Dans les deux lycées, 26,6% des élèves étudient moins de 2 heures, 
# 50,1% entre 2 et 5 heures, 16,5% entre 5 et 10 heures et 6,8% plus de 10 heures. 
# S'il y a 1000 élèves, cela représente 266 élèves étudiant moins de 2 heures, 
# 501 élèves étudiant entre 2 et 5 heures, 165 élèves étudiant entre 5 et 10 heures 
# et 68 élèves étudiant plus de 10 heures. On observe que la majorité des élèves 
# (50,1%) consacrent entre 2 et 5 heures à l'étude, ce qui constitue un temps 
# raisonnable pour le travail personnel. Cependant, 26,6% des élèves étudient moins 
# de 2 heures, ce qui pourrait être insuffisant pour assurer une bonne maîtrise 
# des contenus. Seuls 23,3% des élèves investissent plus de 5 heures dans leurs 
# études, montrant que peu d'élèves consentent à un effort intensif. 
# Cette distribution suggère des disparités importantes dans l'investissement 
# académique des élèves.

study_data <- epu_data %>% count(study_time) %>% mutate(pct = n / sum(n) * 100)
ggplot(study_data, aes(x = factor(study_time, levels = c("<2 hours", 
                                                         "2-5 hours", 
                                                         "5-10 hours", 
                                                         ">10 hours")), 
                       y = pct, fill = study_time)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  labs(title = "Répartition des élèves par temps d'étude (%)", 
       x = "Temps d'étude", y = "Pourcentage", fill = "Temps") + 
  theme_minimal()

# Répartition des élèves par nombre d'échecs scolaires
# Dans les deux lycées, 79,0% des élèves n'ont aucun échec scolaire, 
# 12,7% en ont 1, 4,3% en ont 2 et 4,1% en ont 3 ou plus. 
# S'il y a 1000 élèves, cela représente 790 élèves sans échec, 
# 127 élèves avec 1 échec, 43 élèves avec 2 échecs et 41 élèves 
# avec 3 échecs ou plus. On observe une très forte majorité d'élèves 
# sans antécédent d'échec (79,0%), ce qui indique une bonne performance globale 
# de la population scolaire. 
# Cependant, 21,0% des élèves ont connu au moins un échec scolaire, 
# ce qui représente un groupe non négligeable. 
# La distribution montre une décroissance régulière du nombre d'élèves à mesure 
# que le nombre d'échecs augmente, suggérant que les redoublements répétés 
# concernent une minorité d'élèves. Cette structure révèle une population scolaire 
# relativement performante, bien qu'environ un cinquième des élèves ait rencontré 
# des difficultés académiques.

failures_data <- epu_data %>% count(class_failures) %>% mutate(pct = n / sum(n) * 100)
ggplot(failures_data, aes(x = factor(class_failures), 
                          y = pct, fill = factor(class_failures))) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  labs(title = "Répartition des élèves par nombre d'échecs scolaires (%)", 
       x = "Nombre d'échecs", y = "Pourcentage", fill = "Échecs") + 
  theme_minimal()

# Répartition des élèves par soutien scolaire
# Dans les deux lycées, 12,9% des élèves bénéficient d’un soutien scolaire, 
# contre 87,1% qui n’en bénéficient pas. S'il y a 1000 élèves, 
# cela représente 129 élèves avec soutien et 871 élèves sans soutien. 
# On observe donc une faible proportion d’élèves accompagnés par un dispositif 
# de soutien, alors même qu’environ 21% des élèves ont déjà connu au moins un 
# échec scolaire. Cette situation peut traduire soit une offre limitée de soutien, 
# soit un faible recours à ces dispositifs, et interroge sur la capacité du système 
# à répondre aux besoins des élèves en difficulté.

support_data <- epu_data %>% count(school_support) %>% mutate(pct = n / sum(n) * 100)
ggplot(support_data, aes(x = school_support, y = pct, fill = school_support)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  scale_fill_manual(values = c("red", "green")) + 
  labs(title = "Répartition des élèves par soutien scolaire (%)", 
       x = "Soutien scolaire", y = "Pourcentage", fill = "Soutien") + 
  theme_minimal()

# Répartition des élèves par soutien familial
# Dans les deux lycées, 61,3% des élèves bénéficient d'un soutien familial, 
# contre 38,7% qui n'en bénéficient pas. S'il y a 1000 élèves, cela représente 
# 613 élèves avec soutien familial et 387 élèves sans soutien familial. 
# On observe que plus de 6 élèves sur 10 jouissent du soutien de leur famille, 
# ce qui constitue un atout important pour la réussite scolaire. 
# Cependant, 38,7% des élèves sont dépourvus de ce soutien familial, 
# ce qui peut refléter des situations de précarité socioéconomique, des dynamiques 
# familiales complexes ou une faible implication parentale. 
# Cette distribution révèle des inégalités d'accès au capital social et culturel 
# familial, facteur clé de la reproduction des inégalités scolaires.

family_support_data <- epu_data %>% count(family_support) %>% 
  mutate(pct = n / sum(n) * 100)
ggplot(family_support_data, aes(x = family_support, y = pct, fill = family_support)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  scale_fill_manual(values = c("red", "green")) + 
  labs(title = "Répartition des élèves par soutien familial (%)", 
       x = "Soutien familial", y = "Pourcentage", fill = "Soutien") + 
  theme_minimal()

# Répartition des élèves par suivi de cours supplémentaires
# Dans les deux lycées, 45,8% des élèves suivent des cours supplémentaires, 
# contre 54,2% qui n'en suivent pas. S'il y a 1000 élèves, cela représente 
# 458 élèves suivant des cours supplémentaires et 542 élèves n'en suivant pas. 
# On observe une répartition quasi équilibrée, avec une légère majorité d'élèves 
# sans cours supplémentaires. Cette distribution indique que près de la moitié 
# de la population scolaire investit dans un renforcement académique externe, 
# soit pour rattraper des lacunes, soit pour approfondir leurs apprentissages. 
# Cependant, les cours supplémentaires peuvent également refléter des inégalités 
# socioéconomiques, car leur accès dépend souvent des ressources financières des 
# familles. Cette proportion significative d'élèves (45,8%) ayant recours à des 
# cours supplémentaires soulève des questions sur l'adéquation de l'enseignement 
# offert par les établissements.

extra_classes_data <- epu_data %>% count(extra_classes) %>% 
  mutate(pct = n / sum(n) * 100)
ggplot(extra_classes_data, aes(x = extra_classes, y = pct, fill = extra_classes)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  scale_fill_manual(values = c("red", "green")) + 
  labs(title = "Répartition des élèves par suivi de cours supplémentaires (%)", 
       x = "Cours supplémentaires", y = "Pourcentage", fill = "Cours") + 
  theme_minimal()

# Répartition des élèves par participation à des activités extrascolaires
# Dans les deux lycées, 50,9% des élèves participent à des activités extrascolaires, 
# contre 49,1% qui n'en participent pas. S'il y a 1000 élèves, cela représente 
# 509 élèves participant à des activités extrascolaires et 491 élèves n'en 
# participant pas. On observe une répartition quasi équilibrée, avec une très 
# légère majorité d'élèves engagés dans des activités extrascolaires. 
# Cette distribution indique que l'engagement parascolaire est largement répandu 
# dans la population scolaire, ce qui peut favoriser le développement des 
# compétences sociales, la confiance en soi et un meilleur équilibre entre vie 
# académique et personnelle. Cependant, la présence de près de 50% d'élèves 
# sans activités extrascolaires soulève des questions sur les obstacles à cette 
# participation, qu'ils soient d'ordre financier, géographique ou liés à manque 
# d'intérêt. Cette parité suggère également que les établissements doivent 
# renforcer leurs efforts pour encourager une participation plus large aux 
# activités extrascolaires.

activities_data <- epu_data %>% count(activities) %>% mutate(pct = n / sum(n) * 100)
ggplot(activities_data, aes(x = activities, y = pct, fill = activities)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  scale_fill_manual(values = c("red", "green")) + 
  labs(title = "Répartition des élèves par participation à des activités extrascolaires (%)", 
       x = "Activités extrascolaires", y = "Pourcentage", fill = "Activités") + 
  theme_minimal()

# Répartition des élèves par fréquentation de l'école maternelle
# Dans les deux lycées, 79,5% des élèves ont fréquenté l'école maternelle, 
# contre 20,5% qui ne l'ont pas fréquentée. S'il y a 1000 élèves, cela représente 
# 795 élèves ayant fréquenté la maternelle et 205 élèves n'ayant pas fréquenté 
# la maternelle. On observe une très forte majorité d'élèves ayant bénéficié 
# d'une scolarisation précoce, ce qui constitue un atout important pour la 
# socialisation, l'acquisition du langage et les apprentissages fondamentaux. 
# Cependant, 20,5% des élèves n'ont pas eu accès à cette étape éducative, 
# ce qui peut refléter des inégalités d'accès liées à la disponibilité des 
# structures, aux ressources financières ou à des choix familiaux. 
# Cette disparité pourrait influencer les trajectoires scolaires ultérieures, 
# l'école maternelle jouant un rôle crucial dans la réduction des inégalités 
# de départ. La forte proportion d'élèves ayant fréquenté la maternelle indique 
# cependant une bonne couverture de ce niveau éducatif dans les contextes étudiés.

nursery_data <- epu_data %>% count(nursery_school) %>% mutate(pct = n / sum(n) * 100)
ggplot(nursery_data, aes(x = nursery_school, y = pct, fill = nursery_school)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  scale_fill_manual(values = c("red", "green")) + 
  labs(title = "Répartition des élèves par fréquentation de l'école maternelle (%)", 
       x = "École maternelle", y = "Pourcentage", fill = "Maternelle") + 
  theme_minimal()

# Répartition des élèves par aspiration à l'enseignement supérieur
# Dans les deux lycées, 94,9% des élèves aspirent à poursuivre leurs études 
# dans l'enseignement supérieur, contre 5,1% qui n'y aspirent pas. 
# S'il y a 1000 élèves, cela représente 949 élèves aspirant à l'enseignement 
# supérieur et 51 élèves n'y aspirant pas. On observe une très forte majorité 
# d'élèves porteurs d'ambitions académiques élevées, ce qui constitue un 
# indicateur positif de motivation et de projets professionnels. 
# Cette proportion remarquablement élevée reflète probablement le contexte 
# scolaire des deux lycées, où les élèves sont généralement orientés vers 
# des trajectoires académiques longues. Cependant, 5,1% des élèves ne partagent 
# pas cette aspiration, ce qui peut résulter de trajectoires différentes, 
# de contraintes socioéconomiques, de difficultés scolaires ou de choix orientés 
# vers des formations professionnelles. 
# Cette distribution révèle un alignement fort entre les niveaux scolaires actuels 
# et les aspirations futures, bien qu'il soit important de s'interroger sur la 
# faisabilité de ces ambitions pour tous les élèves.

higher_ed_data <- epu_data %>% count(higher_ed) %>% mutate(pct = n / sum(n) * 100)
ggplot(higher_ed_data, aes(x = higher_ed, y = pct, fill = higher_ed)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  scale_fill_manual(values = c("red", "green")) + 
  labs(title = "Répartition des élèves par aspiration à l'enseignement supérieur (%)", 
       x = "Enseignement supérieur", y = "Pourcentage", fill = "Aspirations") + 
  theme_minimal()

# Répartition des élèves par accès à internet 
# Dans les deux lycées, 83,3% des élèves ont accès à internet, 
# contre 16,7% qui n'en ont pas accès. S'il y a 1000 élèves, 
# cela représente 833 élèves ayant accès à internet et 167 élèves n'en ayant 
# pas accès. On observe une très forte majorité d'élèves disposant d'une connexion 
# internet, ce qui constitue un élément crucial pour l'accès aux ressources 
# pédagogiques, à la recherche documentaire et à l'apprentissage en ligne. 
# Cependant, 16,7% des élèves restent dépourvus d'accès internet, ce qui représente 
# une forme de fracture numérique potentiellement handicapante dans un contexte 
# éducatif de plus en plus digitalisé. Cette proportion non négligeable d'élèves 
# sans accès internet peut creuser les inégalités académiques, particulièrement 
# en cas d'enseignement à distance ou de ressources pédagogiques disponibles 
# uniquement en ligne. Cette disparité soulève des questions sur l'équité éducative 
# et la nécessité de mesures pour réduire cette fracture numérique.

internet_data <- epu_data %>% count(internet_access) %>% mutate(pct = n / sum(n) * 100)
ggplot(internet_data, aes(x = internet_access, y = pct, fill = internet_access)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  scale_fill_manual(values = c("red", "green")) + 
  labs(title = "Répartition des élèves par accès à internet (%)", 
       x = "Accès à internet", y = "Pourcentage", fill = "Internet") + 
  theme_minimal()

# Répartition des élèves par engagement dans une relation amoureuse
# Dans les deux lycées, 33,4% des élèves sont engagés dans une relation amoureuse, 
# contre 66,6% qui ne le sont pas. S'il y a 1000 élèves, cela représente 334 élèves 
# en relation amoureuse et 666 élèves sans relation amoureuse. 
# On observe que deux tiers des élèves ne sont pas engagés dans une relation amoureuse, 
# ce qui correspond à un profil attendu pour des lycéens dont l'âge moyen est 
# généralement entre 15 et 18 ans. 
# La proportion d'un tiers d'élèves en relation amoureuse indique que les 
# relations romantiques concernent une part significative de la population scolaire, 
# ce qui peut influencer divers aspects de leur vie académique et personnelle. 
# Cette distribution révèle une certaine diversité dans les situations relationnelles 
# des élèves, avec des implications potentielles sur leur bien-être, 
# leur concentration et leur investissement académique.

romantic_data <- epu_data %>% count(romantic_relationship) %>% 
  mutate(pct = n / sum(n) * 100)
ggplot(romantic_data, aes(x = romantic_relationship, 
                          y = pct, fill = romantic_relationship)) + 
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) + 
  scale_fill_manual(values = c("red", "green")) + 
  labs(title = "Répartition des élèves par engagement dans une relation amoureuse (%)", 
       x = "Relation amoureuse", y = "Pourcentage", fill = "Relation") + 
  theme_minimal()

# Répartition des élèves par qualité des relations familiales
# Dans les deux lycées, 2,0% des élèves décrivent leurs relations familiales 
# comme très mauvaises, 4,6% comme mauvaises, 17,2% comme neutres, 49,4% comme 
# bonnes et 26,8% comme très bonnes. S'il y a 1000 élèves, cela représente 20 
# élèves avec des relations très mauvaises, 46 élèves avec des relations mauvaises, 
# 172 élèves avec des relations neutres, 494 élèves avec des relations bonnes et 
# 268 élèves avec des relations très bonnes. On observe une distribution fortement 
# positive, avec 76,2% des élèves bénéficiant de relations familiales bonnes ou 
# très bonnes. Cette proportion remarquablement élevée constitue un facteur 
# protecteur majeur pour le bien-être psychosocial et la réussite scolaire des élèves. 
# Cependant, 6,6% des élèves connaissent des relations familiales difficiles 
# ou mauvaises, ce qui représente une minorité vulnérable nécessitant potentiellement 
# un soutien adapté. Cette distribution révèle un climat familial globalement 
# favorable dans la majorité des cas, bien qu'il soit important de s'interroger 
# sur les besoins spécifiques des élèves ayant des relations familiales moins 
# harmonieuses.

epu_data %>%
  mutate(
    family_relationship = factor(family_relationship,
                                 levels = 1:5,
                                 labels = c("very bad", "bad", "neutral", 
                                            "good", "very good"),
                                 ordered = TRUE)) %>%
  count(family_relationship) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ggplot(aes(x = family_relationship, y = pct, fill = family_relationship)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) +
  labs(title = "Répartition des élèves par qualité des relations familiales (%)", 
       x = "Qualité de la relation", y = "Pourcentage", fill = "Relation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Répartition des élèves par temps libre disponible
# Dans les deux lycées, 4,8% des élèves ont très peu de temps libre, 
# 16,2% en ont peu, 39,7% en ont modérément, 29,1% en ont beaucoup et 10,1% 
# en ont énormément. S'il y a 1000 élèves, cela représente 48 élèves avec très 
# peu de temps libre, 162 élèves avec peu de temps libre, 397 élèves avec un 
# temps libre modéré, 291 élèves avec beaucoup de temps libre et 101 élèves 
# avec énormément de temps libre. On observe une distribution relativement 
# équilibrée, avec une concentration autour des catégories intermédiaires et 
# supérieures. En effet, 39,2% des élèves disposent d'un temps libre abondant 
# (beaucoup ou énormément), ce qui leur permet de se détendre, de pratiquer des 
# loisirs et de maintenir un équilibre vie académique-vie personnelle. 
# Cependant, 21,0% des élèves disposent d'un temps libre limité, ce qui peut être 
# lié à des contraintes académiques, familiales ou professionnelles. 
# Cette distribution révèle une population scolaire avec des disponibilités 
# temporelles variables, reflétant potentiellement des différences socioéconomiques 
# et des charges académiques inégales.

epu_data %>% mutate(free_time = factor(free_time,
                                       levels = 1:5,
                                       labels = c("very low", "low", "medium", 
                                                  "high", "very high"),
                                       ordered = TRUE)) %>%
  count(free_time) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ggplot(aes(x = free_time, y = pct, fill = free_time)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) +
  labs(title = "Répartition des élèves par temps libre disponible (%)", 
       x = "Temps libre", y = "Pourcentage", fill = "Temps") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Répartition des élèves par niveau d'activités sociales 
# Dans les deux lycées, 5,8% des élèves ont très peu d'activités sociales, 
# 26,1% en ont peu, 32,9% en ont modérément, 21,8% en ont beaucoup et 13,4% 
# en ont énormément. S'il y a 1000 élèves, cela représente 58 élèves avec très 
# peu d'activités sociales, 261 élèves avec peu d'activités sociales, 329 élèves 
# avec un niveau modéré, 218 élèves avec beaucoup d'activités sociales et 134 
# élèves avec énormément d'activités sociales. On observe une distribution 
# orientée vers les catégories intermédiaires et basses, avec 32,9% des élèves 
# situées au niveau moyen. La majorité des élèves (31,9%) disposent d'un 
# engagement social limité à modéré (peu ou très peu), ce qui peut refléter 
# des profils plus introvertis, des contraintes académiques ou des difficultés 
# sociales. Cependant, 35,2% des élèves bénéficient d'activités sociales 
# importantes (beaucoup ou énormément), ce qui favorise le développement des
# compétences relationnelles et du bien-être psychosocial. 
# Cette distribution révèle une hétérogénéité dans les profils sociaux des élèves, 
# avec une proportion non négligeable d'élèves ayant une vie sociale limitée.

epu_data %>% mutate(social = factor(social,
                                    levels = 1:5,
                                    labels = c("very low", "low", "medium", 
                                               "high", "very high"),
                                    ordered = TRUE)) %>%
  count(social) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ggplot(aes(x = social, y = pct, fill = social)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) +
  labs(title = "Répartition des élèves par niveau d'activités sociales (%)", 
       x = "Activités sociales", y = "Pourcentage", fill = "Social") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Répartition des élèves par consommation d'alcool en semaine
# Dans les deux lycées, 69,9% des élèves ont très peu de consommation d'alcool 
# en semaine, 19,0% en ont peu, 6,6% en ont modérément, 2,3% en ont beaucoup et 
# 2,3% en ont énormément. S'il y a 1000 élèves, cela représente 699 élèves avec 
# très peu de consommation, 190 élèves avec peu de consommation, 66 élèves avec 
# une consommation modérée, 23 élèves avec beaucoup de consommation et 23 élèves 
# avec énormément de consommation. On observe une distribution fortement asymétrique 
# vers les très faibles niveaux, avec 69,9% des élèves affichant une consommation 
# d'alcool quasi inexistante en semaine. Cette proportion très élevée constitue 
# un indicateur positif pour la santé publique et le bien-être des élèves. 
# Cependant, 4,6% des élèves présentent une consommation d'alcool élevée ou 
# très élevée en semaine, ce qui peut représenter un facteur de risque pour 
# leur santé, leur bien-être académique et leur sécurité. 
# Cette distribution révèle que la majorité des élèves adopte des comportements 
# responsables concernant la consommation d'alcool en semaine, bien qu'une 
# minorité soit exposée à des comportements à risque.

epu_data %>% mutate(weekday_alcohol = factor(weekday_alcohol,
                                             levels = 1:5,
                                             labels = c("very low", "low", 
                                                        "medium", "high", "very high"),
                                             ordered = TRUE)) %>%
  count(weekday_alcohol) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ggplot(aes(x = weekday_alcohol, y = pct, fill = weekday_alcohol)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) +
  labs(title = "Répartition des élèves par consommation d'alcool en semaine (%)", 
       x = "Consommation d'alcool en semaine", y = "Pourcentage", fill = "Alcool") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Répartition des élèves par consommation d'alcool le week-end
# Dans les deux lycées, 38,2% des élèves ont très peu de consommation d'alcool 
# le week-end, 21,5% en ont peu, 20,3% en ont modérément, 12,9% en ont beaucoup 
# et 7,1% en ont énormément. S'il y a 1000 élèves, cela représente 382 élèves 
# avec très peu de consommation, 215 élèves avec peu de consommation, 203 élèves 
# avec une consommation modérée, 129 élèves avec beaucoup de consommation et 71 
# élèves avec énormément de consommation. On observe une distribution décroissante, 
# avec 38,2% des élèves affichant une consommation d'alcool très faible le week-end. 
# Comparativement à la consommation en semaine (69,9% très faible), la consommation 
# augmente significativement le week-end, ce qui est un pattern attendu chez les 
# adolescents et jeunes adultes. Cependant, 20,0% des élèves présentent une 
# consommation d'alcool élevée ou très élevée le week-end, ce qui peut représenter 
# un facteur de risque pour leur santé et leur sécurité. 
# Cette distribution révèle un contraste marqué entre la consommation en semaine
# et le week-end, suggérant que les élèves adoptent des comportements différents 
# selon les jours, avec une augmentation notable de la consommation les jours non 
# académiques.

epu_data %>% mutate(weekend_alcohol = factor(weekend_alcohol,
                                             levels = 1:5,
                                             labels = c("very low", "low", 
                                                        "medium", "high", "very high"),
                                             ordered = TRUE)) %>%
  count(weekend_alcohol) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ggplot(aes(x = weekend_alcohol, y = pct, fill = weekend_alcohol)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) +
  labs(title = "Répartition des élèves par consommation d'alcool le week-end (%)", 
       x = "Consommation d'alcool le week-end", y = "Pourcentage", fill = "Alcool") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Répartition des élèves par état de santé perçu
# Dans les deux lycées, 11,9% des élèves décrivent leur état de santé comme 
# très mauvais, 11,4% comme mauvais, 23,0% comme acceptable, 16,7% comme bon et 
# 37,0% comme très bon. S'il y a 1000 élèves, cela représente 119 élèves avec 
# une santé très mauvaise, 114 élèves avec une santé mauvaise, 230 élèves avec 
# une santé acceptable, 167 élèves avec une santé bonne et 370 élèves avec une 
# santé très bonne. On observe une distribution bimodale avec deux pics 
# distincts : un premier autour des catégories basses (23,3% très mauvais ou mauvais) 
# et un second autour de la catégorie très bonne (37,0%). Cette distribution 
# révèle une hétérogénéité importante dans la perception de la santé au sein de 
# la population scolaire. D'un côté, 37,0% des élèves jouissent d'une excellente 
# santé perçue, ce qui est un facteur positif. De l'autre, 23,3% des élèves 
# rapportent des problèmes de santé importants, ce qui peut affecter leur bien-être, 
# leur concentration académique et leur qualité de vie. 
# Cette proportion significative d'élèves en mauvaise santé soulève des enjeux 
# importants en matière de santé scolaire et nécessite une attention particulière.

epu_data %>% mutate(health = factor(health,
                                    levels = 1:5,
                                    labels = c("very bad", "bad", "fair", 
                                               "good", "very good"),
                                    ordered = TRUE)) %>%
  count(health) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ggplot(aes(x = health, y = pct, fill = health)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) +
  labs(title = "Répartition des élèves par état de santé perçu (%)", 
       x = "État de santé", y = "Pourcentage", fill = "Santé") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Répartition des élèves par nombre d'absences
# Dans les deux lycées, 29,1% des élèves ont zéro absence, 33,9% en ont 
# entre 1 et 5, 20,3% en ont entre 6 et 10, 12,9% en ont entre 11 et 20 et 
# 3,8% en ont plus de 20. S'il y a 1000 élèves, cela représente 291 élèves 
# sans absence, 339 élèves avec 1-5 absences, 203 élèves avec 6-10 absences, 
# 129 élèves avec 11-20 absences et 38 élèves avec plus de 20 absences. 
# On observe une distribution décroissante, avec une concentration des élèves 
# dans les catégories d'absences faibles à modérées. 
# En effet, 63,0% des élèves affichent un taux d'absences très faible 
# (0 à 5 absences), ce qui constitut un indicateur positif de l'assiduité scolaire. 
# Cependant, 16,7% des élèves présentent un taux d'absences élevé 
# (11 à plus de 20 absences), ce qui peut refléter des difficultés académiques, 
# des problèmes de motivation ou des contraintes personnelles. 
# Cette proportion non négligeable d'élèves chroniquement absents soulève des 
# enjeux importants en matière d'engagement scolaire et nécessite une intervention 
# ciblée pour comprendre et réduire ces absences.

epu_data %>% mutate(absences_grouped = cut(absences,
                                           breaks = c(-Inf, 0.5, 5.5, 10.5, 20.5, Inf),
                                           labels = c("0", "1-5", "6-10", 
                                                      "11-20", ">20"),
                                           right = TRUE,
                                           ordered_result = TRUE)) %>%
  count(absences_grouped) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ggplot(aes(x = absences_grouped, y = pct, fill = absences_grouped)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5, size = 3) +
  labs(
    title = "Répartition des élèves par nombre d'absences (%)",
    x = "Nombre d'absences",y = "Pourcentage",fill = "Absences") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Répartition des élèves par grade_1
# Dans les deux lycées, 2,3% des élèves obtiennent une note entre 0 et 5, 
# 46,6% obtiennent entre 6 et 10, 40,8% obtiennent entre 11 et 15 et 10,4% 
# obtiennent entre 16 et 20. S'il y a 1000 élèves, cela représente 23 élèves 
# en grande difficulté, 466 élèves avec des résultats faibles à moyens, 408 
# élèves avec des résultats moyens à bons et 104 élèves avec d'excellents résultats. 
# On observe une distribution concentrée autour des notes moyennes (6-15), 
# avec 87,4% des élèves situés dans cette plage. Cette concentration révèle 
# une homogénéité relative de la performance académique au premier trimestre, 
# avec très peu d'élèves en grande difficulté et une minorité d'excellence. 
# La majorité des élèves présente donc des performances académiques acceptables 
# à bonnes dès le début de l'année.

p1 <- epu_data %>% mutate(grade_1_grouped = cut(grade_1,
                                                breaks = c(-Inf, 5, 10, 15, 20),
                                                labels = c("0-5", "6-10", "11-15", 
                                                           "16-20"),
                                                right = TRUE,
                                                ordered_result = TRUE)) %>%
  count(grade_1_grouped) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ggplot(aes(x = grade_1_grouped, y = pct, fill = grade_1_grouped)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) +
  labs(title = "Répartition des élèves par grade_1 (%)", x = "Grade 1", 
       y = "Pourcentage", fill = "Notes") +
  theme_minimal()

p1

# Répartition des élèves par grade_2
# Pour le deuxième trimestre, 7,3% obtiennent 0-5, 41,3% obtiennent 6-10, 
# 43,0% obtiennent 11-15 et 8,4% obtiennent 16-20. S'il y a 1000 élèves, 
# cela représente 73 élèves en grande difficulté, 413 élèves avec des résultats 
# faibles à moyens, 430 élèves avec des résultats moyens à bons et 84 élèves avec 
# d'excellents résultats. Comparé à grade_1, on observe une légère détérioration : 
# le pourcentage d'élèves en grande difficulté passe de 2,3% à 7,3%, tandis que 
# la catégorie 11-15 devient dominant (43,0% contre 40,8%). Cette évolution suggère 
# une concentration accrue vers les notes moyennes, potentiellement due à des 
# difficultés croissantes ou à une adaptation progressive des élèves au cursus.

p2 <- epu_data %>% mutate(grade_2_grouped = cut(grade_2,
                                                breaks = c(-Inf, 5, 10, 15, 20),
                                                labels = c("0-5", "6-10", "11-15", 
                                                           "16-20"),
                                                right = TRUE,
                                                ordered_result = TRUE)) %>%
  count(grade_2_grouped) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ggplot(aes(x = grade_2_grouped, y = pct, fill = grade_2_grouped)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) +
  labs(title = "Répartition des élèves par grade_2 (%)", x = "Grade 2", 
       y = "Pourcentage", fill = "Notes") +
  theme_minimal()

p2

# Répartition des élèves par final_grade
# Pour la note finale, 11,6% obtiennent 0-5, 35,4% obtiennent 6-10, 42,8% 
# obtiennent 11-15 et 10,1% obtiennent 16-20. S'il y a 1000 élèves, cela représente 
# 116 élèves en grande difficulté, 354 élèves avec des résultats faibles à moyens, 
# 428 élèves avec des résultats moyens à bons et 101 élèves avec d'excellents résultats. 
# Comparée aux deux trimestres précédents, la note finale révèle une détérioration 
# plus marquée : le pourcentage d'élèves en grande difficulté double 
# (11,6% contre 7,3% au trimestre 2) et la catégorie 6-10 baisse (35,4% contre 41,3%). 
# Cette progression négative sur l'année scolaire soulève des enjeux importants 
# en matière de soutien pédagogique et d'intervention précoce.

p3 <- epu_data %>% mutate(final_grade_grouped = cut(final_grade,
                                                    breaks = c(-Inf, 5, 10, 15, 20),
                                                    labels = c("0-5", "6-10", "11-15", 
                                                               "16-20"),
                                                    right = TRUE,
                                                    ordered_result = TRUE)) %>%
  count(final_grade_grouped) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ggplot(aes(x = final_grade_grouped, y = pct, fill = final_grade_grouped)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.5) +
  labs(title = "Répartition des élèves par note finale (%)", x = "Note finale", 
       y = "Pourcentage", fill = "Notes") +
  theme_minimal()

p3

# Permet de voir les trois graphiques dans la même fenêtre
library(gridExtra)
grid.arrange(p1, p2, p3, nrow = 1)
