# 04_lexicometrie.R
# Analyse lexicale : questions par an, mots spécifiques (tf-idf) et bigrammes
# Sorties : figures/fig1_evolution.png, figures/fig2_mots_specifiques.png, data/processed/bigrammes.csv

library(here)
library(dplyr)
library(tidyr)
library(ggplot2)
library(tidytext)
source(here("scripts", "style_figures.R"))

corpus <- read.csv(here("data", "processed", "corpus.csv"))
corpus$texte <- gsub("['’]", " ", corpus$texte) # "l'attention" devient "l attention"

# Mots vides : liste standard du français, formules propres aux questions écrites, et noms des espèces (sinon ils sortent en tête partout)
formules <- c("attire", "appelle", "attention", "interroge", "alerte", "ministre", "ministère", "gouvernement", "souhaite", "savoir", "connaître", "entend", "intentions", "madame", "monsieur", "mme", "état", "secrétaire", "ainsi", "afin", "cette", "plus", "être", "dont", "très", "aussi", "comme", "notamment", "également", "contre", "demande", "déjà", "aujourd", "hui")
mots_especes <- c("moustique", "moustiques", "tigre", "tigres", "frelon", "frelons", "asiatique", "asiatiques", "punaise", "punaises", "lit", "lits", "chenille", "chenilles", "processionnaire", "processionnaires", "rat", "rats")
mots_vides <- c(get_stopwords("fr")$word, formules, mots_especes)

# Espèces rangées de la plus citée à la moins citée, effectif dans le titre du panneau
effectifs <- sort(table(corpus$espece), decreasing = TRUE)
ordre_especes <- names(effectifs)
libelles <- as_labeller(setNames(paste0(noms_especes[ordre_especes], " (", effectifs, ")"), ordre_especes))

# Figure 1 : nombre de questions par an et par espèce -------------------------

par_an <- count(corpus, annee, espece)
par_an$espece <- factor(par_an$espece, levels = ordre_especes)
part_frelon <- round(100 * effectifs[["frelon_asiatique"]] / nrow(corpus))

ggplot(par_an, aes(annee, n, fill = espece)) +
  geom_col(width = 0.75) +
  facet_wrap(~ espece, scales = "free_y", labeller = libelles, axes = "all_x") +
  scale_fill_manual(values = couleurs_especes, guide = "none") +
  scale_x_continuous(breaks = c(2018, 2020, 2022, 2024, 2026)) +
  scale_y_continuous(breaks = function(l) unique(floor(pretty(l))), expand = expansion(mult = c(0, 0.05))) +
  labs(
    x = NULL,
    y = NULL,
    title = paste0("Le frelon asiatique concentre ", part_frelon, " % des questions écrites"),
    subtitle = "Questions écrites par an, Assemblée nationale et Sénat ; l'échelle verticale change d'une espèce à l'autre",
    caption = "2017 : à partir du 21 juin. 2026 : jusqu'à novembre. Sources : data.assemblee-nationale.fr, data.senat.fr."
  ) +
  theme_qe() +
  theme(panel.grid.major.x = element_blank())
ggsave(here("figures", "fig1_evolution.png"), width = 9, height = 5.2, dpi = 300)

# Figure 2 : mots spécifiques de chaque espèce (tf-idf) -----------------------
# tf-idf sur le nombre de questions où le mot apparaît, mot présent dans au moins 2 questions

mots <- corpus |>
  unnest_tokens(mot, texte) |>
  filter(!mot %in% mots_vides, !grepl("[0-9]", mot), nchar(mot) > 2) |>
  distinct(id, espece, mot)

specifiques <- mots |>
  count(espece, mot) |>
  filter(n >= 2) |>
  bind_tf_idf(mot, espece, n) |>
  group_by(espece) |>
  slice_max(tf_idf, n = 10, with_ties = FALSE) |>
  ungroup()

specifiques$espece <- factor(specifiques$espece, levels = ordre_especes)

# Barres fines et sans grille verticale : on lit l'ordre des mots plus que la valeur exacte du tf-idf
ggplot(specifiques, aes(tf_idf, reorder_within(mot, tf_idf, espece), fill = espece)) +
  geom_col(width = 0.6) +
  facet_wrap(~ espece, scales = "free", labeller = libelles) +
  scale_y_reordered() +
  scale_fill_manual(values = couleurs_especes, guide = "none") +
  scale_x_continuous(labels = scales::label_number(decimal.mark = ","), expand = expansion(mult = c(0, 0.05))) +
  labs(
    x = "tf-idf (spécificité du mot pour l'espèce)",
    y = NULL,
    title = "Le frelon est lié à l'apiculture, le moustique tigre aux virus",
    subtitle = "Les dix mots les plus spécifiques de chaque espèce, comptés une fois par question et présents dans au moins deux questions",
    caption = "Mots vides, formules des questions écrites et noms des espèces retirés. Sources : data.assemblee-nationale.fr, data.senat.fr."
  ) +
  theme_qe() +
  theme(panel.grid.major.y = element_blank())
ggsave(here("figures", "fig2_mots_specifiques.png"), width = 10, height = 6.5, dpi = 300)

# Cooccurrences : paires de mots consécutifs (bigrammes) -----------------------

bigrammes <- corpus |>
  unnest_tokens(bigramme, texte, token = "ngrams", n = 2) |>
  separate(bigramme, c("mot1", "mot2"), sep = " ") |>
  filter(!mot1 %in% mots_vides, !mot2 %in% mots_vides, !grepl("[0-9]", mot1), !grepl("[0-9]", mot2)) |>
  count(espece, mot1, mot2, sort = TRUE)

write.csv(bigrammes, here("data", "processed", "bigrammes.csv"), row.names = FALSE, fileEncoding = "UTF-8")

print(bigrammes |> group_by(espece) |> slice_head(n = 5), n = 25)

# Questions quasi identiques : deux questions dont plus de 60 % des suites de 5 mots sont communes (rapporté au texte le plus court)
cinq_mots <- corpus |> unnest_tokens(g, texte, token = "ngrams", n = 5) |> distinct(id, g)
cinq_mots <- split(cinq_mots$g, cinq_mots$id)
paires <- combn(names(cinq_mots), 2)
recouvrement <- apply(paires, 2, function(p) {
  a <- cinq_mots[[p[1]]]
  b <- cinq_mots[[p[2]]]
  length(intersect(a, b)) / min(length(a), length(b))
})
doublons <- unique(c(paires[, recouvrement > 0.6]))
cat("\nQuestions ayant au moins un quasi-doublon :", length(doublons), "sur", nrow(corpus), "\n")
print(table(corpus$espece[corpus$id %in% doublons]))
