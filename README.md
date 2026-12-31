# ContingencyTBL

**Décrire, tester et interpréter l’association entre deux variables catégorielles.**

ContingencyTBL est une application pédagogique **R/Shiny** consacrée aux tableaux de contingence. À partir d’un exemple ou d’effectifs saisis dans une grille, elle relie la lecture du tableau, les graphiques, les tests d’indépendance et les mesures d’association.

Son objectif est d’aider à répondre à trois questions : **les variables sont-elles associées ? Quelles catégories portent cette association ? Quelle est son ampleur ?**

- [Utiliser l’application en ligne](https://shiny.dcstats.org/ContingencyTBL/)
- [Consulter le manuel pédagogique](https://dcstats.org/ContingencyTBL/)

## Objectifs pédagogiques

L’application permet de travailler les notions suivantes :

- effectifs observés et attendus, pourcentages conjoints et conditionnels ;
- hypothèse d’indépendance, résidus et contributions au khi-deux ;
- conditions d’utilisation des approximations et apport des méthodes exactes ou simulées ;
- choix d’un indice selon le niveau de mesure des variables ;
- distinction entre risque, cote, risque relatif et rapport de cotes ;
- interprétation d’un facteur de Bayes en fonction du plan d’échantillonnage ;
- distinction entre simulation sous l’indépendance et bootstrap.

Elle s’adresse aux étudiants, aux enseignants et aux personnes qui souhaitent comprendre une analyse de contingence en manipulant les effectifs et en examinant les explications associées aux résultats.

## Fonctionnalités

| Domaine | Contenu |
| --- | --- |
| Tableau actif | Deux variables de 2 à 6 catégories, noms personnalisables et niveaux nominal ou ordinal. |
| Description | Effectifs, marges, pourcentages, fréquences attendues, résidus et contributions. |
| Graphiques | Barres juxtaposées, barres empilées à 100 % et mosaïque colorée selon les résidus de Pearson. |
| Tests d’indépendance | Khi-deux de Pearson, rapport de vraisemblance G², correction de Yates en 2 × 2 et valeur *p* Monte Carlo. |
| Procédures exactes | Fisher en 2 × 2 avec illustration de la distribution hypergéométrique ; Fisher-Freeman-Halton en R × C, avec simulation lorsque le calcul exact échoue. |
| Tableaux 2 × 2 | Risques, différence de risques, cotes, risque relatif, rapport de cotes et intervalles de confiance. |
| Approche bayésienne | Facteur de Bayes BF₁₀ avec choix du plan d’échantillonnage. |
| Simulation | Distribution sous l’indépendance à marges fixées ou variabilité par bootstrap. |
| Export | Téléchargement du tableau actif en CSV UTF-8. |

### Mesures d’association

Les sorties s’adaptent au niveau de mesure déclaré :

- **Variables nominales** : V de Cramér, T de Tschuprow, coefficient de contingence, lambda et tau de Goodman et Kruskal, information mutuelle et coefficients d’incertitude de Theil.
- **Tableaux 2 × 2** : phi signé et coefficients Q et Y de Yule.
- **Deux variables ordinales** : gamma de Goodman et Kruskal, tau-b de Kendall, tau-c de Stuart, d de Somers et test d’association linéaire par linéaire.
- **Une variable nominale et une ordinale** : comparaison des rangs par Kruskal-Wallis et mesure d’effet associée.

Les formules et les commentaires aident à comprendre ce que chaque indice mesure et les conséquences du choix d’une variable explicative.

## Exemples intégrés

L’application propose notamment :

- le Titanic : sexe et survie ;
- le Titanic : classe et survie ;
- la couleur des cheveux et des yeux ;
- la dégustation de thé de Fisher ;
- la scolarité et la participation, pour deux variables ordinales ;
- le mode de participation et la satisfaction, pour une variable nominale et une ordinale ;
- une petite table présentant de faibles effectifs attendus.

Les notes affichées précisent le contexte des exemples et distinguent les données classiques des scénarios fictifs.

## Installation et lancement

### Dépendances

Installez les packages suivants dans la console R :

```r
install.packages(c("shiny", "rhandsontable", "ggplot2", "BayesFactor"))
```

RStudio est facultatif. Un navigateur web sert à afficher l’interface.

### Lancement local

Clonez ou téléchargez le dépôt et conservez **`app.R` et `global.R` dans le même dossier**.

Depuis ce dossier, exécutez :

```r
shiny::runApp(".", launch.browser = TRUE)
```

Dans RStudio, vous pouvez aussi ouvrir `app.R` et cliquer sur **Run App**.

## Première analyse guidée

**Besoin :** déterminer comment la survie varie entre les hommes et les femmes dans le tableau du Titanic, puis distinguer la description de cette différence et son analyse statistique.

1. Dans **Exemple**, choisissez **Titanic : sexe et survie (2 × 2)**. Vérifiez les étiquettes : le sexe est en lignes et la survie en colonnes.
2. Ouvrez **Tableaux**. Comparez les pourcentages de survivants à l’intérieur de chaque ligne. Leur dénominateur est l’effectif du groupe considéré : environ **21,2 % chez les hommes** et **73,2 % chez les femmes** dans cet exemple.
3. Ouvrez **Graphiques** et examinez les barres empilées à 100 %. Elles rendent les proportions comparables malgré les effectifs différents des deux groupes. La mosaïque ajoute une lecture des écarts à l’indépendance.
4. Dans **Analyse → Test du khi-deux**, examinez les effectifs attendus, les conditions d’approximation et les contributions des cellules. Reliez le résultat du test aux différences de profils déjà observées.
5. Consultez **Analyse → Tableau 2 × 2 : risques et cotes**. Identifiez la catégorie traitée comme événement et le groupe de référence avant de lire les rapports. Un rapport de cotes et un risque relatif expriment des contrastes différents.
6. Dans **Théorie → Mesures d’association**, relevez le V de Cramér. Il complète le test en décrivant l’intensité de l’association.
7. Dans **Simulation**, choisissez le **V de Cramér**, le mode **Rééchantillonnage (bootstrap)** et 10 000 tableaux. Cliquez sur **Lancer la simulation** pour examiner sa variabilité et l’intervalle percentile affiché.

**Conclusion de cette exploration :** la différence de survie se décrit d’abord par les proportions conditionnelles. Le test examine sa compatibilité avec l’indépendance ; les indices et les intervalles complètent cette lecture. L’ensemble décrit une association dans ces données, sans établir à lui seul une relation causale.

Le manuel prolonge ce parcours avec les petits effectifs, les variables ordinales et l’approche bayésienne.

## Saisir son propre tableau

1. Choisissez **Saisie libre**.
2. Réglez le nombre de lignes et de colonnes.
3. Nommez les variables A et B et indiquez leur niveau de mesure.
4. Saisissez les catégories dans l’ordre voulu, en les séparant par des points-virgules.
5. Inscrivez les effectifs dans la grille. Les résultats se mettent à jour après modification.

Chaque cellule contient un **effectif entier non négatif**. Une case vide vaut zéro ; chaque ligne et chaque colonne doit comporter au moins une observation. Les pourcentages sont calculés par l’application à partir de ces effectifs.

Pour une variable ordinale, placez les catégories de la plus basse à la plus élevée. Leur ordre intervient dans les mesures ordinales.

Le bouton **Télécharger (CSV)** exporte le tableau actif avec ses étiquettes, au format UTF-8 et avec un séparateur point-virgule.

## Deux simulations, deux questions

| Mode | Question | Construction |
| --- | --- | --- |
| **Sous l’indépendance (marges fixées)** | Que produirait le hasard si les variables étaient indépendantes ? | Tirage de tableaux conservant les totaux des lignes et des colonnes ; comparaison de la statistique observée à cette distribution. |
| **Rééchantillonnage (bootstrap)** | Comment l’indice varierait-il d’un échantillon à l’autre ? | Rééchantillonnage à partir des proportions observées ; les marges peuvent varier et un intervalle percentile à 95 % est affiché. |

La **graine aléatoire** permet de reproduire les calculs simulés. Conservez aussi le tableau, la statistique, le mode et le nombre de répétitions. La graine agit sur les simulations ; les effectifs observés sont définis par l’exemple ou la saisie.

## Repères d’interprétation

- Le diagnostic de l’approximation du khi-deux porte sur les **effectifs attendus**.
- Une valeur *p* ne mesure ni l’ampleur de l’association ni la probabilité que l’hypothèse nulle soit vraie.
- Le choix d’un indice dépend du niveau de mesure et de la question. Certains indices décrivent une association symétrique ; d’autres une direction de prédiction.
- Dans un tableau 2 × 2, l’ordre des lignes et des colonnes détermine les catégories de référence et le sens des contrastes.
- En présence de cellules nulles, la sortie distingue les estimations approchées corrigées de celles issues de Fisher.
- Le facteur de Bayes dépend du modèle et du plan d’échantillonnage sélectionné : effectif total fixé, totaux des lignes fixés, totaux des colonnes fixés ou modèle de Poisson.
- Une analyse de contingence suppose des observations compatibles avec le plan retenu. Des mesures appariées ou répétées demandent une méthode adaptée.

## Organisation du projet

| Fichier | Rôle |
| --- | --- |
| `app.R` | Interface Shiny, gestion du tableau actif, sorties et commentaires interactifs. |
| `global.R` | Exemples, fonctions statistiques, calculs de simulation et fonctions graphiques. |
| `README.md` | Présentation, installation et parcours de prise en main. |

## Signaler un problème

Indiquez le tableau utilisé, les catégories et leur ordre, les niveaux de mesure, le plan d’échantillonnage éventuel, ainsi que les étapes qui déclenchent le problème. Pour une simulation, ajoutez la graine et le nombre de répétitions. Les informations de session R peuvent être obtenues avec `sessionInfo()`.

## Licence

Code de l’application : GPL-3.0. Voir le fichier `LICENSE`.

Manuel (dossier `Manuel/`) : [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/deed.fr). Vous pouvez le copier, l’adapter et le distribuer à des fins non commerciales, en citant l’auteur et en partageant vos adaptations sous la même licence.

## Auteur

**Daniel Coulombe — DCStats**
