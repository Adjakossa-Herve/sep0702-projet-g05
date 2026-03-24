rm(list = ls())

library(readr)
library(factoextra)
library(FactoMineR)
library(Factoshiny)
library(dplyr)

# Prétraitement des données
data <- read.csv("data/student_math_clean.csv")

epu_data <- data %>%
  select(-student_id) %>%
  rename(school_choice = school_choice_reason,
         extra_classes = extra_paid_classes)

# Catégories de notes
epu_data <- epu_data %>%
  mutate(grade_cat = cut(as.numeric(final_grade),
                         breaks = c(0, 10, 14, 17, 20),
                         labels = c("Faible", "Moyen", "Bon", "Très bon"),
                         include.lowest = TRUE))

# Catégories d'âge
epu_data <- epu_data %>%
  mutate(age_cat = cut(as.numeric(age),
                       breaks = c(15, 17, 19, 21, 22),
                       labels = c("15-17", "17-19", "19-21", "21-22"),
                       include.lowest = TRUE))

# Catégories de qualité des relations familiales
epu_data <- epu_data %>% mutate(
  family_cat = factor(family_relationship,
                      levels = 1:5,
                      labels = c("very bad", "bad", "neutral", 
                                 "good", "very good"),
                      ordered = TRUE))

# Catégories de temps libre
epu_data <- epu_data %>% mutate(free_time_cat = factor(free_time,
                                                       levels = 1:5,
                                                       labels = c("very low", "low", "medium", 
                                                                  "high", "very high"),
                                                       ordered = TRUE))

# Catégories de niveau d'activités sociales
epu_data <- epu_data %>% mutate(social_cat = factor(social,
                                                    levels = 1:5,
                                                    labels = c("very low", "low", "medium", 
                                                               "high", "very high"),
                                                    ordered = TRUE))

# Catégories de consommation d'alcool la semaine
epu_data <- epu_data %>% mutate(weekday_alcohol_cat = factor(weekday_alcohol,
                                                             levels = 1:5,
                                                             labels = c("very low", "low", 
                                                                        "medium", "high", "very high"),
                                                             ordered = TRUE))

# Catégories de consommation d'alcool le weekend 
epu_data <- epu_data %>% mutate(weekend_alcohol_cat = factor(weekend_alcohol,
                                                             levels = 1:5,
                                                             labels = c("very low", "low", 
                                                                        "medium", "high", "very high"),
                                                             ordered = TRUE))

# Catégories d'état de santé
epu_data <- epu_data %>% mutate(health_cat = factor(health,
                                                    levels = 1:5,
                                                    labels = c("very bad", "bad", "fair", 
                                                               "good", "very good"),
                                                    ordered = TRUE))

# Catégories d'absences
epu_data <- epu_data %>% mutate(absences_cat = cut(absences,
                                                   breaks = c(0, 5, 10, 20, 40, 75),
                                                   labels = c("0-5", "5-10", "10-20", 
                                                              "20-40", "40-75"),
                                                   include.lowest = TRUE))

# ACM (analyse multivariée)

# Variables qualitatives les plus significatives
mca_data <- epu_data %>%
  select(age_cat, mother_education, father_education, mother_job, 
         school_support, free_time_cat,grade_cat)

# Avec Factoshiny 
MCAshiny(mca_data)

# ACM avec grade_cat en quali sup 
res.MCA<-MCA(mca_data,quali.sup=c(7),graph=FALSE)
plot.MCA(res.MCA, choix='var',title="Graphe des variables")
plot.MCA(res.MCA,invisible= 'ind',title="Graphe de l'ACM",label =c('var','quali.sup'))

# Valeurs propres
fviz_eig(res.MCA,choice="eigenvalue", ncp = Inf) +
  geom_abline(slope = 0, intercept = 1/7, colour = "red")

# Le premier axe oppose un niveau d'éducation faible des parents avec un niveau 
# élevé. Ainsi, mother_education_primary, mother_education_higher, father_education_higher
# father_education_primary et teacher sont les modalités les plus contributives pour
# cet axe. Néanmoins, nous pouvons constater sur le graphique de l'ACM, que le niveau
# d'éducation faible est corrélé avec des résultats faibles des lycéens en Mathématiques. 
# D'autre part, nous avons le niveau d'éducation élevé corrélé avec des résultats 
# plus élevés ("bon","moyen","très bon"). 

# Le deuxième axe met en évidence l'opposition entre un niveau d'éducation secondaire 
# des parents et d'emplois peu qualifiés de la mère avec un niveau faible d'éducation 
# et le statut de femme au foyer de la mère. De plus, sur le graphique de l'ACM, nous
# pouvons constater que l'emploi de la mère et le niveau d'éducation des parents ont
# une influence sur la réussite scolaire. Ainsi, plus le niveau d'éducation est élevé
# et plus l'emploi est qualifié plus les élèves réussissent. 

# Cet axe distingue principalement les élèves de 19-21 ans, ceux ayant un père de 
# niveau secondaire, ceux bénéficiant d’un soutien scolaire et ceux ayant un temps 
# libre moyen ou très élevé. Ces facteurs contribuent à différencier certains profils 
# d’élèves. Les autres modalités ne sont pas représentées de manière fiable sur cet
# axe, donc Dim 3 ne permet pas d’interpréter le “profil opposé” ou les élèves avec 
# moins de réussite.

# Cet axe distingue les élèves âgés de 21-22 ans et ceux bénéficiant d’un soutien 
# scolaire, qui représentent des conditions favorables à la réussite scolaire. 
# À l’opposé, les élèves plus jeunes (17-19 ans) et disposant de très peu de temps 
# libre sont moins favorisés. Ainsi, l’axe 4 met en évidence l’influence de l’âge, 
# du soutien scolaire et du temps libre sur la réussite des élèves.
