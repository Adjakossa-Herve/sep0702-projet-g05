# SEP0702 – Analyse exploratoire des performances scolaires

## 1. Objectif

Ce projet réalise une Analyse Exploratoire des Données (AED) sur les performances scolaires en mathématiques d’élèves portugais.  
L’objectif est d’identifier les facteurs socio-démographiques, familiaux et comportementaux associés à la réussite scolaire.

---

## 2. Source des données

- Source : UCI Machine Learning Repository  
- Dataset : Student Performance Data Set  
- Référence : Cortez, P., & Silva, A. (2008)  
  "Using Data Mining to Predict Secondary School Student Performance"  
  https://archive.ics.uci.edu/ml/datasets/Student+Performance  

- Nombre d’observations : 395  
- Nombre de variables : 33  

⚠️ Remarque : seules les données relatives aux mathématiques ont été retenues.

---

## 3. Description des variables

(ton tableau est conservé ici sans modification)

---

## 4. Méthodologie

### 4.1 Préparation des données

- Vérification des types de variables  
- Absence de valeurs manquantes (données déjà nettoyées en amont)  

⚠️ Limite : absence de contrôle direct sur le processus de nettoyage initial.

---

### 4.2 Analyse exploratoire

#### a. Analyse univariée
- Distribution des variables
- Statistiques descriptives

#### b. Analyse bivariée
- Tableaux de contingence
- Comparaison des distributions

#### c. Tests statistiques

- Test du Chi-deux de Pearson  
- Test exact de Fisher (si effectifs faibles)

Seuil de significativité : α = 5 %

Référence :
Agresti, A. (2013). *Categorical Data Analysis*. Wiley.

---

### 4.3 Analyse multivariée

- Analyse des Correspondances Multiples (ACM)

Objectif :
- identifier des profils d’élèves
- analyser les structures de dépendance entre variables qualitatives

Référence :
Greenacre, M. (2017). *Correspondence Analysis in Practice*. CRC Press.

---

### 4.4 Visualisation

- Diagrammes en barres
- Histogrammes
- Graphiques de proportions

---

## 5. Résultats principaux

### 5.1 Analyse univariée

Distribution des notes :
- 0–5 : 11,6 %
- 6–10 : 35,4 %
- 11–15 : 42,8 %
- 16–20 : 10,1 %

⚠️ Interprétation prudente :
Ces résultats décrivent une distribution, mais ne permettent pas d’inférer une évolution temporelle sans données longitudinales.

---

### 5.2 Analyse bivariée

Principaux résultats :

- Effet du milieu de résidence (urbain > rural)
- Influence du niveau d’éducation parental
- Effet significatif de certaines professions parentales
- Effet modéré du soutien familial

⚠️ Limite :
Les relations observées sont **associatives et non causales**

---

### 5.3 Analyse multivariée

- Les profils favorables combinent :
  - niveau d’éducation élevé des parents
  - professions qualifiées
- Les profils défavorables :
  - faible capital éducatif
  - conditions sociales moins favorables

---

## 6. Limites de l’étude

- Données transversales → pas d’inférence causale  
- Biais de sélection possible (2 écoles uniquement)  
- Variables auto-déclarées (biais de mesure)  
- Interprétation de l’ACM partiellement subjective  

---

## 7. Structure du projet
