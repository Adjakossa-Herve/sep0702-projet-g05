rm(list = ls())

library(readr)
library(dplyr)
library(ggplot2)
library(scales)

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

# Analyse bivariée

# Répartition des notes par école
# On observe que les élèves du lycée MS réussissent globalement moins que ceux 
# du lycée GP. En effet, dans le lycée GP, 5% ont de très bonnes notes (entre 17-20) 
# et 14% ont des bonnes notes (entre 14-17) contre 2% et 11% pour le lycée MS. 
# De plus, 59% des élèves du lycée MS ont des mauvaises notes (entre 0 et 10) contre
# 46% pour GP. Ce graphique met donc en évidence la légère influence du lycée 
# fréquenté par les élèves sur les notes obtenues. 

epu_data %>%
  group_by(school, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(school) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = school, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "École", y = "Pourcentage", fill = "Catégories de notes",
       title = "Répartition des notes par école") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$school)
fisher.test(tab,simulate.p.value=TRUE)
# 0.4608 > 0.05 pas significatif statistiquement

# Répartition des notes par genre
# Nous remarquons que les hommes réussissent légèrement mieux que les femmes. 
# En effet, 6% des hommes ont de très bonnes notes contre 3% pour les femmes. 
# D'autre part, 43% des hommes ont des mauvaises notes contre 50% pour les femmes.
# Ce graphique nous montre donc que le genre a une légère influence sur la réussite
# des élèves. 

epu_data %>%
  group_by(sex, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(sex) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = sex, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Genre", y = "Pourcentage", fill = "Catégories de notes",
       title = "Répartition des notes par genre") +
  theme_minimal()
tab <- table(epu_data$final_grade,epu_data$sex)
fisher.test(tab,simulate.p.value=TRUE)
# 0.2444 > 0.05 pas significatif statistiquement

# Répartition des notes par catégories d'âge
# Dans notre graphique, nous pouvons voir que l'âge a une réelle influence sur 
# la réussite scolaire. Ainsi, 100% des élèves entre 21 et 22 ans et 50% des élèves 
# entre 19 et 21 ans, obtiennent des notes très faibles contre 43% et 58% pour 
# ceux qui ont entre 15 et 17 ans et 17 et 19 ans. Les élèves les plus jeunes 
# semblent réussir donc mieux que les plus âgés. 

epu_data %>%
  group_by(age_cat, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(age_cat) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = age_cat, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Age", y = "Pourcentage", fill = "Catégories de notes",
       title = "Répartition des notes par catégories d'âge") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$age_cat)
fisher.test(tab,simulate.p.value=TRUE)
# 0.02449 < 0.05 significatif statistiquement

# Répartition des notes par type d'adresse
# Nous observons que le type d'adresse a une forte influence sur la réussite des 
# élèves. En effet, 5% des élèves provenant d'un milieu urbain ont de très bonnes
# notes et 16% ont de bonnes notes contre 3% et 8% pour ceux provenant d'un 
# milieu rural. De plus, 44% des élèves provenant d'un milieu urbain ont de mauvaises
# notes contre 57% pour le mileu rural. Finalement, les lycéens habitant en zone
# urbaine réussissent nettement mieux. 

epu_data %>%
  group_by(address_type, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(address_type) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = address_type, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Type d'adresse", y = "Pourcentage", fill = "Catégories de notes",
       title = "Répartition des notes par type d'adresse") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$address_type)
fisher.test(tab)
# 0.1319 > 0.05 pas significatif statistiquement

# Répartition des notes par taille de famille
# On remarque que la taille de la famille a une légère influence sur les notes
# obtenues. Ainsi, nous avons 44% des élèves issus de petites famille 
# (<= 3 membres) qui ont de mauvaises notes contre 48% pour ceux issus de grandes
# familles (>3). L’écart reste faible, mais les lycéens issus de petites familles 
# semblent légèrement mieux réussir.

epu_data %>%
  group_by(family_size, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(family_size) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = family_size, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Taille de famille", y = "Pourcentage", fill = "Catégories de notes",
       title = "Répartition des notes par taille de famille") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$family_size)
chisq.test(tab)
# 0.8132 > 0.05 pas significatif statistiquement

# Répartition des notes par statut parental
# Le statut parental a une forte influence sur la réussite scolaire. 
# Ainsi, 48% des lycéens ayant des parents vivant ensemble ont de mauvaises notes
# contre 39% pour ceux ayant des parents vivant séparément. D'autre part, 10% de 
# ces derniers ont de très bonnes notes contre 4% pour les parents vivant ensembles.
# Les élèves ont donc de meilleures notes lorsque les parents vivent séparément.  

epu_data %>%
  group_by(parent_status, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(parent_status) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = parent_status, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Statut parental", y = "Pourcentage", fill = "Catégories de notes",
       title = "Répartition des notes par statut parental") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$parent_status)
fisher.test(tab,simulate.p.value=TRUE)
# 0.2699 > 0.05 pas significatif statistiquement

# Répartition des notes par niveau d'éducation de la mère
# La réussite scolaire a fortement tendance à augmenter avec le niveau d’éducation 
# de la mère. Les élèves dont la mère possède un niveau d’études supérieur sont 
# proportionnellement ceux ayant les meilleures notes.
# À l’inverse, les élèves dont la mère a un niveau d’éducation très faible 
# (4th grade) obtiennent des notes faibles. En effet, 64% des lycéens ayant une mère
# avec un faible niveau d'éducation ont de mauvaises notes contre 36% pour ceux
# ayant une mère avec un très bon niveau d'éducation (higher education). 

epu_data %>%
  group_by(mother_education, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(mother_education) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = mother_education, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Niveau d'éducation de la mère", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par niveau d'éducation de la mère") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$mother_education)
fisher.test(tab,simulate.p.value=TRUE)
# 0.001499 < 0.05 très significatif statistiquement

# Répartition des notes par niveau d'éducation du père 
# Nous pouvons faire la même conclusion que pour la mère. Ainsi, plus le niveau
# d'éducation du père est élevé plus l'élève a de meilleurs résultats. 
# Le niveau d’éducation du père a donc une influence, mais elle est moins régulière 
# et moins marquée que celle observée pour la mère. Ainsi, pour les niveaux primary 
# education (4th grade) et 5th to 9th grade, la proportion de notes faibles est 
# la plus élevée (62%). Les élèves dont le père a un niveau « higher education » 
# ont une proportion de notes faibles plus faible (32%). 

epu_data %>%
  group_by(father_education, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(father_education) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = father_education, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Niveau d'éducation du père", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par niveau d'éducation du père") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$father_education)
fisher.test(tab,simulate.p.value=TRUE)
# 0.03498 < 0.05 significatif statistiquement

# Répartition des notes par profession de la mère
# Les élèves dont la mère travaille dans le domaine de la santé tendent à avoir 
# de meilleures notes que ceux dont la mère est au foyer ou dans d’autres professions. 
# La profession de la mère a un effet conséquent sur la réussite scolaire. En effet, 
# 6% et 26% des lycéens ayant une mère travaillant dans le domaine de la santé ont 
# de très bonnes notes (17-20) et de bonnes notes (14-17) contre 2% et 8% pour ceux
# ayant des mères au foyer. 

epu_data %>%
  group_by(mother_job, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(mother_job) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = mother_job, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Profession de la mère", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par profession de la mère") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$mother_job)
fisher.test(tab,simulate.p.value=TRUE)
# 0.002499 < 0.05 très significatif statistiquement

# Répartition des notes par profession du père
# La profession du père a également un réel effet sur les notes, avec une influence 
# particulièrement positive quand le père est enseignant. 
# Globalement, les pères enseignants semblent associés à des élèves qui 
# réussissent mieux. Ainsi, 14% et 28% des lycéens ayant un père professeur ont 
# de très bonnes notes (17-20) et de bonnes notes (14-17) contre 5% et 15% pour 
# ceux qui ont un père au foyer. 

epu_data %>%
  group_by(father_job, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(father_job) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = father_job, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Profession du père", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par profession du père") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$father_job)
fisher.test(tab,simulate.p.value=TRUE)
# 0.1744 > 0.05 pas significatif statistiquement

# Répartition des notes par choix d'école
# Nous remarquons une légère influence entre le choix de l’école et la 
# réussite scolaire. Les élèves dans des écoles choisies pour leur réputation 
# ont tendance à mieux réussir. Les élèves dans des écoles choisies par proximité 
# ou par la localisation ont une proportion plus élevée de notes faibles. 
# Le choix stratégique d’école (réputation) semble légèrement bénéfique pour la 
# performance. En effet, 16% et 5% des lycéens qui ont choisis le lycée pour sa 
# réputation ont de très bonnes et bonnes notes contre 13% et 5% pour le choix 
# de la localisation par exemple. 

epu_data %>%
  group_by(school_choice, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(school_choice) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = school_choice, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Choix d'école", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par choix d'école") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$school_choice)
fisher.test(tab,simulate.p.value=TRUE)
# 0.979 > 0.05 pas significatif statistiquement

# Répartition des notes par tuteur
# Le tuteur a une influence significative sur la réussite des lycéens. En effet, 
# lorsque les tuteurs sont les parents de l'enfant on observe de meilleurs
# résultats (5% et 15% pour la mère et 4% et 13% pour le père) que lorsqu'il
# s'agit d'une autre personne (3% et 6%). 

epu_data %>%
  group_by(guardian, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(guardian) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = guardian, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Tuteur", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par tuteur") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$guardian)
fisher.test(tab,simulate.p.value=TRUE)
# 0.8546 > 0.05 pas significatif statistiquement

# Répartition des notes par temps de trajet
# On remarque que le temps de trajet a une forte influence sur la réussite scolaire. 
# Ainsi, plus le temps de trajet est long plus les résultats sont mauvais. 
# Nous avons 0% de très bonnes notes et de bonnes notes pour les trajets de plus 
# d'une heure contre 5% et 15% pour ceux de moins de 15min. 

epu_data %>%
  group_by(travel_time, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(travel_time) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = travel_time, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Temps de trajet", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par temps de trajet") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$travel_time)
fisher.test(tab,simulate.p.value=TRUE)
# 0.5302 > 0.05 pas significatif statistiquement

# Répartition des notes par temps d'étude
# Nous observons que plus le temps d'étude est élevé plus la réussite l'est. 
# Le temps d'étude a donc une influence modérée sur les résultats obtenus.

epu_data %>%
  group_by(study_time, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(study_time) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = study_time, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Temps d'étude", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par temps d'étude") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$study_time)
fisher.test(tab,simulate.p.value=TRUE)
# 0.1389 > 0.05 pas significatif statistiquement

# Répartition des notes par soutien scolaire
# Le soutien scolaire a une très forte influence sur les notes obtenues. 
# Ainsi, 0% des lycéens ayant du soutien scolaire ont de très bonnes notes 
# et 4% de bonnes notes contre 5% et 15% pour ceux qui n'en ont pas. 

epu_data %>%
  group_by(school_support, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(school_support) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = school_support, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Soutien scolaire", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par soutien scolaire") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$school_support)
fisher.test(tab,simulate.p.value=TRUE)
# 0.009495 < 0.05 significatif statistiquement

# Répartition des notes par soutien familial
# Le soutien familial a une légère influence sur la réussite scolaire.
# En effet, 4% des lycéens ayant du soutien familial ont de très bonnes notes 
# et 13% de bonnes notes contre 5% et 15% pour ceux qui n'en ont pas.

epu_data %>%
  group_by(family_support, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(family_support) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = family_support, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Soutien familial", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par soutien familial") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$family_support)
chisq.test(tab)
# 0.8776 > 0.05 pas significatif statistiquement

# Répartition des notes par suivi de cours supplémentaires
# Le suivi de cours supplémentaires a une légère influence sur la réussite scolaire.
# En effet, 4% des lycéens ayant des cours supplémentaires ont de très bonnes notes 
# et 13% de bonnes notes contre 5% et 14% pour ceux qui n'en ont pas.

epu_data %>%
  group_by(extra_classes, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(extra_classes) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = extra_classes, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Cours supplémentaires", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par suivi de cours supplémentaires") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$extra_classes)
chisq.test(tab)
# 0.6908 > 0.05 pas significatif statistiquement

# Répartition des notes par participation à des activités extrascolaires
# La participation à des activités extrascolaires a une légère influence 
# sur la réussite scolaire.
# En effet, 5% des lycéens ayant des cours supplémentaires ont de très bonnes notes 
# et 14% de bonnes notes contre 4% et 13% pour ceux qui n'en ont pas.

epu_data %>%
  group_by(activities, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(activities) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = activities, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Activités extrascolaires", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par participation à des activités extrascolaires") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$activities)
chisq.test(tab)
# 0.9631 > 0.05 pas significatif statistiquement

# Répartition des notes par fréquentation de l'école maternelle
# La fréquentation de l'école maternelle a une influence modérée sur la réussite 
# scolaire. Ainsi, 5% des lycéens ayant fréquentés l'école maternelle ont de très 
# bonnes notes et 14% de bonnes notes contre 1% et 14% pour ceux qui ne l'ont pas 
# fréquenté.

epu_data %>%
  group_by(nursery_school, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(nursery_school) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = nursery_school, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Ecole maternelle", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par fréquentation de l'école maternelle") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$nursery_school)
fisher.test(tab,simulate.p.value=TRUE)
# 0.3168 > 0.05 pas significatif statistiquement

# Répartition des notes par accès à internet 
# L'accès à internet permet aux élèves de mieux réussir scolairement. 
# Ainsi, 5% des lycéens ayant accès à internet ont de très 
# bonnes notes et 16% de bonnes notes contre 3% et 5% pour ceux qui ne l'ont pas 
# fréquenté. Cette variable a donc une très forte influence sur les notes obtenues. 

epu_data %>%
  group_by(internet_access, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(internet_access) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = internet_access, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Accès à internet ", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par accès à internet") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$internet_access)
fisher.test(tab,simulate.p.value=TRUE)
# 0.4248 < 0.05 significatif statistiquement

# Répartition des notes par engagement dans une relation amoureuse
# L'engagement dans une relation amoureuse a une légère influence 
# sur les résultats obtenus. En effet, 1% des lycéens ayant une relation amoureuse 
# ont de très bonnes notes et 13% de bonnes notes contre 6% et 14% pour ceux 
# qui ne l'ont pas fréquenté. Néanmoins, 47% des élèves ayant une relation amoureuse 
# ont des notes faibles contre 48% pour ceux qui n'en ont pas. 

epu_data %>%
  group_by(romantic_relationship, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(romantic_relationship) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = romantic_relationship, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Relation amoureuse", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par engagement dans une relation amoureuse") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$romantic_relationship)
chisq.test(tab)
# 0.0583 > 0.05 ~presque significatif statistiquement

# Répartition des notes par qualité des relations familiales
# La qualité des relations familiales a une grande influence 
# sur les résultats obtenus. En effet, 7% des lycéens ayant une très bonne relation
# familiale ont de très bonnes notes et 16% de bonnes notes contre 0% et 12% 
# pour ceux en ayant une très mauvaise. 

epu_data %>%
  group_by(family_cat, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(family_cat) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = family_cat, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Qualité des relations familiales", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par qualité des relations familiales") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$family_cat)
fisher.test(tab,simulate.p.value=TRUE)
# 0.6017 > 0.05 pas significatif statistiquement

# Répartition des notes par temps libre disponible
# Les élèves ayant très peu de temps libre obtiennent les pires résultats : 63 % 
# ont des notes faibles. Lorsque le temps libre passe à low, les performances 
# s’améliorent : seulement 31 % de notes faibles et 23 % de bons ou très bons résultats.
# Néanmoins, les catégories medium, high et very high ne montrent pas d’amélioration 
# nette : medium 52 % de notes faibles, high 49 % de notes faibles et very high 
# 40 % de notes faibles, malgré 24 % de bons ou très bons résultats
# Finalement, trop peu de temps libre est défavorable, mais avoir beaucoup de temps 
# libre n’améliore pas forcément les résultats scolaires.

epu_data %>%
  group_by(free_time_cat, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(free_time_cat) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = free_time_cat, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Temps libre disponible", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par temps libre disponible") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$free_time_cat)
fisher.test(tab,simulate.p.value=TRUE)
# 0.04498 < 0.05 significatif statistiquement

# Répartition des notes par niveau d'activités sociales
# Les élèves ayant très peu d’activités sociales montrent des résultats relativement 
# contrastés : 48 % ont des notes faibles, mais 22 % obtiennent de bonnes notes.
# Lorsque le niveau d’activités sociales passe à low, les performances sont meilleures. 
# La catégorie medium reste assez stable avec 44 % de notes faibles et 20 % de bons 
# ou très bons résultats. En revanche, pour les élèves ayant un niveau high ou 
# very high d’activités sociales, les résultats se dégradent :
# Donc les élèves ayant un niveau d’activités sociales faible ou modéré obtiennent 
# globalement de meilleurs résultats, tandis que des activités sociales trop 
# nombreuses semblent associées à une plus forte proportion de notes faibles.

epu_data %>%
  group_by(social_cat, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(social_cat) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = social_cat, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Niveau d'activités sociales", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par niveau d'activités sociales") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$social_cat)
fisher.test(tab,simulate.p.value=TRUE)
# 0.1344 > 0.05 pas significatif statistiquement

# Répartition des notes par consommation d'alcool en semaine
# La consommation d'alcool en semaine a une très forte influence sur la réussite
# des lycéens. En effet, ceux consommant beaucoup voir énormément d'alcool n'ont pas 
# de bons résultats (0%) alors que ceux ne consommant pas beaucoup d'alcool réussissent
# mieux (6% et 3% de très bonnes notes). 

epu_data %>%
  group_by(weekday_alcohol_cat, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(weekday_alcohol_cat) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = weekday_alcohol_cat, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Consommation d'alcool en semaine", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par consommation d'alcool en semaine") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$weekday_alcohol_cat)
fisher.test(tab,simulate.p.value=TRUE)
# 0.3208 > 0.05 pas significatif statistiquement

# Répartition des notes par consommation d'alcool le weekend
# Les résultats nous montrent que des performances scolaires sont afféctées 
# lorsque la consommation d’alcool le weekend augmente. Les élèves buvant 
# très peu obtiennent moins de notes faibles (~40 %) et davantage de résultats 
# moyens ou bons. 
# Les niveaux élevés de consommation affichent, quant à eux, les proportions 
# les plus fortes de notes faibles (57–61 %) et très peu de bons ou très bons 
# résultats.

epu_data %>%
  group_by(weekend_alcohol_cat, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(weekend_alcohol_cat) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = weekend_alcohol_cat, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Consommation d'alcool le weekend", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par consommation d'alcool le weekend") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$weekend_alcohol_cat)
fisher.test(tab,simulate.p.value=TRUE)
# 0.1604 > 0.05 pas significatif statistiquement

# Répartition des notes par état de santé
# L’état de santé perçu est aussi lié aux performances scolaires. 
# Les élèves déclarant un mauvais état de santé présentent plus 
# de notes faibles (51–53 %) et très peu de bons résultats. 
# Ceux en “good” ou “very good health” obtiennent davantage de notes moyennes 
# à bonnes.
# Un meilleur état de santé est donc associé à de meilleurs résultats. 

epu_data %>%
  group_by(health_cat, grade_cat) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(health_cat) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = health_cat, y = prop, fill = grade_cat)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5), size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Etat de santé", y = "Pourcentage", 
       fill = "Catégories de notes",
       title = "Répartition des notes par état de santé") +
  theme_minimal()
tab <- table(epu_data$grade_cat,epu_data$health_cat)
fisher.test(tab,simulate.p.value=TRUE)
# 0.2144 > 0.05 pas significatif statistiquement
