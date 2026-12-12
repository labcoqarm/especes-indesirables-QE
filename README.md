# Espèces « indésirables » dans les questions écrites parlementaires (2017-2026)

J'ai voulu voir comment les députés et les sénateurs parlent du moustique tigre, du frelon asiatique, des punaises de lit, de la chenille processionnaire et des rats quand ils écrivent au gouvernement, et si leur façon d'en parler dépend du département qu'ils représentent. C'est un petit projet de novembre 2026, fait pour m'entraîner à l'analyse de textes en R ; tout se refait à partir des données ouvertes de l'Assemblée nationale, du Sénat et de l'Insee.

## Ce que montrent les 388 questions

Entre le 29 juin 2017 et le 3 novembre 2026, le corpus compte 388 questions écrites, 283 à l'Assemblée et 105 au Sénat. Le frelon asiatique écrase les autres espèces avec 283 questions, alors que le rat des villes n'apparaît que 6 fois.

Chaque espèce a son vocabulaire. Le moustique tigre est un sujet de santé dans 86 % des questions (dengue, chikungunya, rôle de vecteur), les punaises de lit relèvent de la nuisance et du logement, et le frelon pose d'abord un problème économique aux apiculteurs.

Le territoire joue aussi. Rapportées à la population, les questions sur le frelon viennent surtout des départements ruraux : 6,5 par million d'habitants, contre 1,6 dans les départements urbains. Pour les punaises de lit c'est l'inverse, 0,8 contre 0,3, avec un pic très net en 2023, l'année où les infestations à Paris ont fait la une.

![Registre dominant par espèce](figures/fig3_types_discours.png)

![Cartes](figures/fig4_cartes.png)

![Selon le type de département](figures/fig5_densite.png)

Deux autres figures donnent l'évolution par année (`fig1_evolution.png`) et les mots propres à chaque espèce (`fig2_mots_specifiques.png`).

## Données

| Source | Contenu | Utilisation |
|---|---|---|
| [data.assemblee-nationale.fr](https://data.assemblee-nationale.fr) | Questions écrites des 15e, 16e et 17e législatures (JSON) et fichier des mandats des députés | Texte, date, département de l'auteur |
| [data.senat.fr](https://data.senat.fr/la-base-questions/) | Base « Questions » (dump PostgreSQL) | Texte, date, département de l'auteur |
| [Insee, COG 2025](https://www.insee.fr/fr/information/8377162) | Liste officielle des départements | Codes et noms harmonisés |
| [Insee, grille de densité 2025](https://www.insee.fr/fr/information/8571524) | Typologie des départements (rural, intermédiaire, urbain) et population communale | Comparaison urbain/rural, taux par habitant |
| [france-geojson](https://github.com/gregoiredavid/france-geojson) | Contours simplifiés des départements | Cartes |

Toutes ces données sont sous Licence ouverte. Les fichiers bruts (environ 1,5 Go) ne sont pas versionnés : les scripts les téléchargent.

## Méthode

Une question entre dans le corpus si l'espèce figure dans son titre ou revient au moins deux fois dans son texte. La recherche porte sur la question seulement, jamais sur la réponse du ministre, avec les mêmes motifs pour les deux chambres (`regles_corpus.R`, scripts 00 à 03). Quatre faux positifs relus à la main sont retirés : des rats de laboratoire et un rat cité comme proie du putois.

Le script 04 fait la lexicométrie avec `tidytext` (fréquences, mots spécifiques par tf-idf, bigrammes, questions presque identiques). Le script 05 classe chaque question avec un dictionnaire de cinq registres : santé, nuisance, biodiversité, économie et action publique. Les termes de chaque registre sont comptés et le plus fréquent l'emporte ; une égalité donne « mixte ». Le script 06 calcule les taux par million d'habitants, par département et par type de département, puis cartographie le registre dominant là où au moins trois questions sont classées.

J'ai préféré un dictionnaire à un topic modeling. Sur 388 textes dont les trois quarts parlent du frelon, un modèle de thèmes aurait surtout retrouvé les espèces, alors qu'un dictionnaire donne des catégories qu'on peut lire et contester.

## Limites

La 14e législature (2012-2017) manque. Le serveur de l'Assemblée coupe le téléchargement de son archive, depuis R comme depuis un navigateur (essais du 24/11/2026), et le Sénat est restreint à la même période pour comparer deux sources équivalentes.

Le département de l'auteur n'est pas forcément celui où se pose le problème : un élu peut relayer une inquiétude nationale ou la demande d'une organisation professionnelle.

Le dictionnaire est fait à la main. Il ignore les négations et le contexte, et ses registres se chevauchent (« logement » compte comme nuisance) ; pour le valider, il faudrait coder deux fois à la main un échantillon de questions.

Avec 6 questions sur les rats et 20 sur la chenille processionnaire, aucune conclusion territoriale n'est possible pour ces deux espèces. Les cartes ne montrent pas l'outre-mer.

65 questions sur 388 ont au moins un quasi-doublon, c'est-à-dire une autre question dont plus de 60 % des suites de cinq mots sont identiques (42 sur le frelon, 10 sur le moustique tigre, 9 sur les punaises de lit). Elles sont comptées séparément parce qu'elles disent le poids d'une préoccupation au Parlement, mais elles gonflent certains mots.

## Reproduire

Ouvrir `moustique_tigre_QE.Rproj` dans RStudio, puis lancer les scripts dans l'ordre :

```r
install.packages(c("here", "stringr", "jsonlite", "curl", "readxl", "dplyr", "tidyr", "ggplot2", "tidytext", "stopwords", "sf", "gridExtra"))

for (s in c("00_verif_donnees", "01_corpus_AN", "02_corpus_Senat", "03_fusion", "04_lexicometrie", "05_typologie", "06_cartes")) {
  source(file.path("scripts", paste0(s, ".R")), encoding = "UTF-8")
}
```

Durée totale : environ 15 minutes, surtout du téléchargement et la lecture des 84 000 fichiers de l'Assemblée.

- `scripts/00_verif_donnees.R` : téléchargement des questions AN et premier repérage du moustique tigre
- `scripts/regles_corpus.R` : motifs des espèces, règle de sélection, nettoyage HTML
- `scripts/01_corpus_AN.R` : corpus Assemblée nationale et départements des auteurs
- `scripts/02_corpus_Senat.R` : corpus Sénat (lecture directe du dump)
- `scripts/03_fusion.R` : fusion, faux positifs, COG, densité
- `scripts/04_lexicometrie.R` : évolution, tf-idf, bigrammes, quasi-doublons
- `scripts/05_typologie.R` : registres de discours
- `scripts/06_cartes.R` : cartes et comparaison urbain/rural
- `data/processed/` : corpus et tableaux produits
- `figures/` : figures

Armand Lecoq, novembre 2026.
