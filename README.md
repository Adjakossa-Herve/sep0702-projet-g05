# SEP0702 Projet G05

## Introduction 

Ce projet réalise une Analyse Exploratoire des Données sur un jeu de données relatif aux performances scolaires en mathématiques des lycéens portugais. L'analyse vise à identifier et mettre en évidence les facteurs déterminants de la réussite scolaire en fonction de divers attributs socio-démographiques, familiaux, scolaires et comportementaux. Les variables étudiées incluent notamment le genre, l'âge, le type d'adresse (urbain/rural), le niveau d'éducation des parents, la profession des parents, le soutien scolaire et familial, l'accès à internet, la qualité des relations familiales, le temps d'étude, ainsi que les comportements sociaux et de consommation d'alcool.

En outre, le projet inclut des tests d'hypothèses (test du Chi-deux de Pearson et test exact de Fisher) afin de déterminer statistiquement l'impact de chaque variable explicative sur les performances finales en mathématiques. Une approche multivariée, basée notamment sur l'Analyse des Correspondances Multiples (ACM), complète cette exploration en mettant au jour les profils d'élèves et les associations de variables susceptibles d'influencer significativement la réussite scolaire.


## Objectifs du projet

Les principaux objectifs de ce projet sont les suivants :

•	Explorer le jeu de données et obtenir des informations descriptives sur les performances scolaires en mathématiques selon différents attributs socio-démographiques, familiaux, scolaires et comportementaux.
•	Réaliser des analyses univariées pour caractériser la distribution des variables clés (notes finales, âge, genre, etc.).
•	Réaliser des analyses bivariées systématiques en croisant la variable de performance (notes finales catégorisées) avec chaque variable explicative.
•	Effectuer des tests d'hypothèses (Chi-deux de Pearson et test exact de Fisher) afin de déterminer quelles associations sont statistiquement significatives et donc pertinentes pour expliquer la réussite scolaire.
•	Réaliser une analyse multivariée (Analyse des Correspondances Multiples) pour identifier les profils d'élèves et les patterns d'association entre variables.
•	Visualiser les données à travers des diagrammes en barres empilés avec proportions et étiquettes de pourcentages pour mieux comprendre les structures sous-jacentes et les tendances observées.
•	Synthétiser les résultats pour proposer une compréhension globale des facteurs déterminants de la performance scolaire en mathématiques.

## Contexte des Données
Les données proviennent de Kaggle : High School Student Performance and Demographics et concernent des élèves issus de deux écoles portugaises : Gabriel Pereira (GP) et Mousinho da Silveira (MS). Elles couvrent des informations concernant leur environnement familial, leurs habitudes d'étude, leur santé, leurs loisirs, ainsi que leurs notes scolaires.
Dans le cadre de cette analyse, nous avons choisi de concentrer l'étude exclusivement sur les performances des lycéens en mathématiques. Bien que le jeu de données initial comprenne également des informations relatives aux résultats en portugais, seules les observations portant sur la matière « mathématiques » ont été retenues. Cette restriction permet de garantir l'homogénéité des variables académiques analysées et d'assurer une interprétation rigoureuse des distributions, des comparaisons et des tests statistiques réalisés à partir de ce sous-ensemble.


## Description du Jeu de Données

Le jeu de données utilisé dans ce projet contient 395 observations d'élèves issus de deux écoles portugaises et comprend 33 variables caractérisant les dimensions suivantes :

| Variable              | Type                  | Description                                                          |
| --------------------- | --------------------- | -------------------------------------------------------------------- |
| school                | Qualitative nominale  | École fréquentée (GP – Gabriel Pereira, MS – Mousinho da Silveira)   |
| sex                   | Qualitative nominale  | Sexe de l'élève (F – Féminin, M – Masculin)                          |
| age                   | Quantitative discrète | Âge de l'élève (en années)                                           |
| address_type          | Qualitative nominale  | Type d'adresse de résidence (U – Urbain, R – Rural)                  |
| family_size           | Qualitative nominale  | Taille de la famille (LE3 ≤3 membres, GT3 >3 membres)                |
| parent_status         | Qualitative nominale  | Statut parental (T – Parents ensemble, A – Parents séparés)          |
| mother_education      | Qualitative ordinale  | Niveau d'éducation de la mère (0–4, du plus bas au plus élevé)       |
| father_education      | Qualitative ordinale  | Niveau d'éducation du père (0–4, du plus bas au plus élevé)          |
| mother_job            | Qualitative nominale  | Profession de la mère (teacher, health, services, at_home, other)    |
| father_job            | Qualitative nominale  | Profession du père (teacher, health, services, at_home, other)       |
| family_relationship   | Qualitative ordinale  | Qualité des relations familiales (1–5, très mauvaises à excellentes) |
| school_choice_reason  | Qualitative nominale  | Raison du choix de l'école (home, reputation, course, other)         |
| guardian              | Qualitative nominale  | Tuteur légal (mother, father, other)                                 |
| travel_time           | Qualitative ordinale  | Temps de trajet école–domicile (1–4, de <15 min à >1h)               |
| study_time            | Qualitative ordinale  | Temps d'étude hebdomadaire (1–4, de <2h à >10h)                      |
| class_failures        | Quantitative discrète | Nombre d'échecs scolaires antérieurs (0–4)                           |
| school_support        | Qualitative nominale  | Bénéfice d'un soutien scolaire (yes/no)                              |
| family_support        | Qualitative nominale  | Bénéfice d'un soutien familial (yes/no)                              |
| extra_paid_classes    | Qualitative nominale  | Suivi de cours particuliers payants (yes/no)                         |
| activities            | Qualitative nominale  | Participation à des activités extrascolaires (yes/no)                |
| nursery_school        | Qualitative nominale  | Fréquentation de l'école maternelle (yes/no)                         |
| higher_ed             | Qualitative nominale  | Aspiration à poursuivre les études supérieures (yes/no)              |
| internet_access       | Qualitative nominale  | Accès à internet au domicile (yes/no)                                |
| romantic_relationship | Qualitative nominale  | Engagement dans une relation amoureuse (yes/no)                      |
| free_time             | Qualitative ordinale  | Temps libre disponible (1–5, très peu à très élevé)                  |
| social                | Qualitative ordinale  | Fréquence des sorties avec amis (1–5, très rarement à très souvent)  |
| weekday_alcohol       | Qualitative ordinale  | Consommation d'alcool en semaine (1–5, très faible à très élevée)    |
| weekend_alcohol       | Qualitative ordinale  | Consommation d'alcool le weekend (1–5, très faible à très élevée)    |
| health                | Qualitative ordinale  | État de santé perçu (1–5, très mauvais à très bon)                   |
| absences              | Quantitative discrète | Nombre d'absences scolaires (0–93)                                   |
| grade_1               | Quantitative continue | Note du premier semestre en mathématiques (0–20)                     |
| grade_2               | Quantitative continue | Note du deuxième semestre en mathématiques (0–20)                    |
| final_grade           | Quantitative continue | Note finale en mathématiques (0–20) – Variable dépendante principale |                                    |

L'analyse se concentre exclusivement sur la matière mathématiques, avec comme variable dépendante la note finale (final_grade), qui a été recodée en quatre catégories ordinales : "Faible" (0–10), "Moyen" (10–14), "Bon" (14–17) et "Très bon" (17–20).


# Méthodologie

Le projet suit une approche structurée pour explorer et analyser le jeu de données :

a. Nettoyage des données

La base de données utilisée dans cette étude était déjà préalablement épurée. Les problèmes liés aux valeurs manquantes avaient été traités, les doublons supprimés et les valeurs aberrantes identifiées et corrigées en amont. Par conséquent, la phase de préparation des données s’est limitée à une vérification de la cohérence des types de données et de leur conformité avec les variables étudiées, sans qu’un nettoyage supplémentaire ne soit nécessaire.

b. Exploration des données

La phase d’exploration comprend plusieurs types d’analyses afin d’obtenir une compréhension approfondie du jeu de données :

i. Analyse univariée

Analyse de chaque variable individuellement afin d’en comprendre la distribution et d’identifier d’éventuelles valeurs aberrantes.
Exemple : distribution des élèves par type d'école, distribution des élèves par genre (%), distribution des élèves par âge....etc

ii. Analyse bivariée

Étude des relations entre deux variables afin d’identifier l’influence de certains facteurs sur les performances scolaires.
Exemple : impact de l’établissement fréquenté (lycée MS ou lycée GP) sur la répartition des notes des élèves, mettant en évidence des différences de performance selon le lycée.

iii. Analyse multivariée

Examen des interactions entre plusieurs variables qualitatives afin d’identifier des profils d’élèves et les facteurs combinés associés à la réussite scolaire en faisant une Analyse en correspondance multiple.
Exemple : analyse conjointe du niveau d’éducation des parents, de la profession de la mère, de l’âge, du soutien scolaire et du temps libre, montrant que des niveaux d’éducation parentale élevés et des emplois plus qualifiés sont associés à de meilleures catégories de notes, tandis que des niveaux d’éducation plus faibles sont corrélés à des performances scolaires plus faibles.

c. Tests d’hypothèses

Réalisation de tests statistiques afin d’évaluer l’existence d’une relation significative entre les variables étudiées.
Exemple d’hypothèse : il n’existe pas de relation statistiquement significative entre la catégorie de notes des élèves et l’établissement fréquenté. Le test exact de Fisher appliqué au tableau de contingence entre les catégories de notes et le lycée indique une p-value supérieure au seuil de 5 %, ce qui conduit à ne pas rejeter l’hypothèse nulle et à conclure à l’absence de différence statistiquement significative entre les deux établissements.

d. Visualisation

Création de visualisations afin de représenter les résultats de l’analyse.
Des diagrammes en barres, des Histogrammes, des comparaisons par groupes sont utilisés pour illustrer les principaux résultats.

## Résultats principaux (Insights)

- Analyse univariée

La répartition des notes finales montre que 11,6 % des élèves obtiennent une note comprise entre 0 et 5, 35,4 % entre 6 et 10, 42,8 % entre 11 et 15 et 10,1 % entre 16 et 20.Cette distribution met en évidence une détérioration des performances sur l’année scolaire, marquée par une augmentation significative de la proportion d’élèves en grande difficulté et une diminution de la catégorie intermédiaire, soulignant des enjeux importants en matière de suivi pédagogique.

- Analyse bivariée

Le type d’adresse apparaît comme un facteur fortement associé à la réussite scolaire. Les élèves résidant en zone urbaine obtiennent plus fréquemment de bonnes et de très bonnes notes que ceux vivant en zone rurale. À l’inverse, la proportion d’élèves ayant des notes faibles est nettement plus élevée en milieu rural
Le niveau d’éducation du père est associé aux performances scolaires des élèves. Les élèves dont le père possède un niveau d’éducation élevé présentent une proportion plus faible de notes faibles, tandis que ceux dont le père a un niveau d’éducation primaire ou intermédiaire concentrent les proportions les plus élevées de résultats faibles. Cette influence est néanmoins moins régulière et moins marquée que celle observée pour le niveau d’éducation de la mère.
La profession de la mère exerce une influence notable sur la réussite scolaire. Les élèves dont la mère travaille dans le domaine de la santé obtiennent plus fréquemment de bonnes et de très bonnes notes que ceux dont la mère est au foyer ou exerce d’autres professions, indiquant un effet conséquent du statut professionnel maternel sur les résultats scolaires.
La profession du père est également associée aux performances scolaires, avec une influence particulièrement positive lorsque le père est enseignant. Les élèves concernés présentent une proportion plus élevée de bonnes et de très bonnes notes.
Le soutien familial exerce une influence plus modérée sur la réussite scolaire. Les différences observées entre les élèves bénéficiant d’un soutien familial et ceux n’en bénéficiant pas restent limitées, suggérant un effet réel mais relativement faible.

- Analyse multivariée

Niveau d’éducation et profession des parents :Les niveaux d’éducation élevés des parents sont corrélés à des catégories de notes plus favorables, tandis que les niveaux d’éducation faibles sont associés à des performances scolaires plus faibles.
Profils socio-éducatifs et réussite scolaire : Des emplois plus qualifiés et des niveaux d’éducation plus élevés sont associés à de meilleurs résultats scolaires, alors que des niveaux d’éducation faibles et le statut de mère au foyer sont davantage liés à des performances plus faibles.
Âge, soutien scolaire et temps libre : Les élèves plus âgés et bénéficiant d’un soutien scolaire apparaissent dans des configurations plus favorables à la réussite, tandis que certains profils plus jeunes ou disposant de peu de temps libre sont associés à des conditions moins favorables.

# Difficultés majeures 

La principale difficulté rencontrée réside dans la nécessité de changer de base de données, celle initialement utilisée présentant un intérêt analytique limité au regard des objectifs du projet. Par ailleurs, l’interprétation de l’analyse des correspondances multiples s’est révélée plus ou moins complexe pour nous, certaines dimensions étant difficiles à interpréter de manière optimale.


# Structure du projet

Le dépôt contient les fichiers suivants :

sep0702-projet-g05.Rproj : contenant l’ensemble de l’analyse exploratoire des données.

student_math_clean.csv : fichier de données (à placer dans le répertoire spécifié ici data).

README.md : fichier de documentation du projet.


# Instructions d’installation

Cloner le dépôt sur votre machine locale :

git clone https://gitlab-mi.univ-reims.fr/grei0001/sep0702-projet-g05.git


