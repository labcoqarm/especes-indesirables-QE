# 05_typologie.R
# Typologie des discours par dictionnaire : pour chaque question, on compte les termes de cinq registres et on retient le registre dominant.
# Sorties : data/processed/corpus_types.csv, figures/fig3_types_discours.png

library(here)
library(stringr)
library(dplyr)
library(ggplot2)
source(here("scripts", "style_figures.R"))

corpus <- read.csv(here("data", "processed", "corpus.csv"), colClasses = c(code_dep = "character"))

# Dictionnaire : \\w* accepte toutes les fins de mot (allerg\\w* pour allergie, allergique)
registres <- list(
  sante = c("santé", "sanitaires?", "maladies?", "dengue", "chikungunya", "zika", "virus", "piqûres?", "allerg\\w*", "respiratoires?", "urtica\\w*", "leptospirose", "infect\\w*", "épidém\\w*", "vecteurs?", "médec\\w*", "patients?"),
  nuisance = c("nuisances?", "gêne", "désagréments?", "qualité de vie", "sommeil", "insalubr\\w*", "hygiène", "détresse", "psycholog\\w*", "logements?", "infest\\w*", "inquiét\\w*"),
  biodiversite = c("biodiversité", "invasi\\w*", "envahissant\\w*", "exotiques?", "écosystèmes?", "pollinis\\w*", "faune", "flore", "prédat\\w*", "environnement\\w*", "espèces? protégées?"),
  economie = c("coûts?", "coûteu\\w*", "financ\\w*", "rembours\\w*", "prise en charge", "filières?", "apicult\\w*", "économi\\w*", "pertes?", "productions?", "indemnis\\w*", "euros?", "ruches?"),
  action_publique = c("plan national", "stratégie", "réglementation", "décrets?", "arrêtés?", "législati\\w*", "classement", "compétences?", "collectivités?", "maires?", "préfe\\w*", "dispositifs?", "moyens", "obligat\\w*")
)

texte <- str_to_lower(paste(corpus$titre, corpus$texte))
for (r in names(registres)) {
  motif <- regex(paste0("\\b(", paste(registres[[r]], collapse = "|"), ")\\b"))
  corpus[[r]] <- str_count(texte, motif)
}

# Registre dominant : celui qui a le plus d'occurrences. En cas d'égalité : "mixte".
scores <- as.matrix(corpus[names(registres)])
maxi <- apply(scores, 1, max)
n_max <- rowSums(scores == maxi)
corpus$type <- ifelse(maxi == 0, "aucun", ifelse(n_max > 1, "mixte", names(registres)[max.col(scores, ties.method = "first")]))

print(table(corpus$espece, corpus$type))

write.csv(corpus, here("data", "processed", "corpus_types.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# Contrôle à l'œil : 2 titres tirés au hasard par registre
set.seed(1)
corpus |> group_by(type) |> slice_sample(n = 2) |> select(type, espece, titre) |> print(n = 20)

# Figure 3 : part de chaque registre dominant, par espèce ---------------------

parts <- corpus |>
  count(espece, type) |>
  group_by(espece) |>
  mutate(part = n / sum(n), effectif = sum(n)) |>
  ungroup() |>
  mutate(libelle = paste0(noms_especes[espece], " (", effectif, ")"))

# Espèces rangées par effectif, la plus citée en haut
ordre <- parts |> distinct(libelle, effectif) |> arrange(effectif) |> pull(libelle)
parts$libelle <- factor(parts$libelle, levels = ordre)
parts$type <- factor(parts$type, levels = names(couleurs_registres))

part_sante_moustique <- with(parts, round(100 * part[espece == "moustique_tigre" & type == "sante"]))

# Étiquettes directement dans les barres (à la manière de Datawrapper), seulement quand le segment est assez large
ggplot(parts, aes(part, libelle, fill = type)) +
  geom_col(position = position_stack(reverse = TRUE), width = 0.7, colour = "white", linewidth = 0.4) +
  geom_text(
    aes(group = type, label = ifelse(part >= 0.08, scales::percent(part, accuracy = 1, suffix = " %"), ""), colour = type %in% c("economie", "mixte", "aucun")),
    position = position_stack(vjust = 0.5, reverse = TRUE),
    size = 3.2,
    show.legend = FALSE
  ) +
  scale_colour_manual(values = c(`TRUE` = "grey15", `FALSE` = "white"), guide = "none") +
  scale_x_continuous(labels = scales::label_percent(suffix = " %"), expand = expansion(mult = c(0, 0.01))) +
  scale_fill_manual(values = couleurs_registres, labels = noms_registres, name = NULL) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    x = NULL,
    y = NULL,
    title = paste0("Le moustique tigre est un sujet de santé (", part_sante_moustique, " % des questions), le frelon un sujet économique"),
    subtitle = "Registre dominant de chaque question écrite, d'après un dictionnaire de termes ; effectif entre parenthèses",
    caption = "Mixte : deux registres à égalité. Aucun terme : aucun mot du dictionnaire dans la question. Sources : data.assemblee-nationale.fr, data.senat.fr."
  ) +
  theme_qe() +
  theme(legend.position = "top", legend.justification = "left", legend.location = "plot", panel.grid.major.y = element_blank())
ggsave(here("figures", "fig3_types_discours.png"), width = 10, height = 4.6, dpi = 300)
