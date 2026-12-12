# 06_cartes.R
# Taux de questions par département, registre dominant et comparaison par type de département
# Sorties : figures/fig4_cartes.png, figures/fig5_densite.png, data/processed/taux_par_densite.csv

library(here)
library(dplyr)
library(ggplot2)
library(readxl)
library(sf)
source(here("scripts", "style_figures.R"))

corpus <- read.csv(here("data", "processed", "corpus_types.csv"), colClasses = c(code_dep = "character"))

# Contours des départements métropolitains (france-geojson, simplifiés d'après IGN Admin Express)
geo <- here("data", "raw", "departements.geojson")
if (!file.exists(geo)) {
  curl::curl_download("https://raw.githubusercontent.com/gregoiredavid/france-geojson/master/departements-version-simplifiee.geojson", geo)
}
departements <- st_read(geo, quiet = TRUE) |> st_transform(2154) # Lambert-93

# Population par département (grille Insee, 2022) ; code à 3 caractères en outre-mer
communes <- read_excel(here("data", "raw", "insee_grille_densite_2025.xlsx"), sheet = "Maille communale", skip = 4)
communes$code_dep <- ifelse(startsWith(communes$CODGEO, "97"), substr(communes$CODGEO, 1, 3), substr(communes$CODGEO, 1, 2))
population <- communes |> group_by(code_dep) |> summarise(pop = sum(PMUN22))

densite <- read_excel(here("data", "raw", "insee_grille_densite_2025.xlsx"), sheet = "Maille départementale", skip = 4) |>
  select(code_dep = DEP, densite = LIBDENS)

# Indicateurs par département ---------------------------------------------------
# Registre dominant : calculé seulement s'il y a au moins 3 questions classées (hors "mixte" et "aucun"), sinon trop fragile.

registre_dep <- corpus |>
  filter(!type %in% c("mixte", "aucun")) |>
  count(code_dep, type) |>
  group_by(code_dep) |>
  filter(sum(n) >= 3) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  select(code_dep, registre = type)

indicateurs <- population |>
  left_join(count(corpus, code_dep, name = "questions"), by = "code_dep") |>
  mutate(questions = coalesce(questions, 0L), taux = questions / pop * 1e6) |>
  left_join(registre_dep, by = "code_dep") |>
  left_join(densite, by = "code_dep")

carte <- departements |> left_join(indicateurs, by = c("code" = "code_dep"))
stopifnot(!anyNA(carte$pop))

# Figure 4 : deux cartes côte à côte -------------------------------------------

# Flèche du nord fine et échelle en simple trait, en gris, pour ne pas concurrencer les données (carte en Lambert-93, mètres)
echelle_nord <- function(emprise, km) {
  larg <- emprise[["xmax"]] - emprise[["xmin"]]
  haut <- emprise[["ymax"]] - emprise[["ymin"]]
  x0 <- emprise[["xmin"]] + larg * 0.02
  y0 <- emprise[["ymin"]] + haut * 0.03
  xn <- emprise[["xmax"]] - larg * 0.04
  yn <- emprise[["ymax"]] - haut * 0.12
  list(
    annotate("segment", x = x0, xend = x0 + km * 1000, y = y0, yend = y0, colour = "grey35", linewidth = 0.4),
    annotate("segment", x = c(x0, x0 + km * 1000), xend = c(x0, x0 + km * 1000), y = y0, yend = y0 + haut * 0.012, colour = "grey35", linewidth = 0.4),
    annotate("text", x = x0 + km * 500, y = y0 + haut * 0.03, label = paste(km, "km"), size = 2.8, colour = "grey35"),
    annotate("segment", x = xn, xend = xn, y = yn, yend = yn + haut * 0.07, colour = "grey35", linewidth = 0.4, arrow = arrow(length = unit(1.6, "mm"), type = "closed")),
    annotate("text", x = xn, y = yn + haut * 0.1, label = "N", size = 3, colour = "grey35")
  )
}
emprise <- st_bbox(carte)

# Classes à bornes rondes plutôt qu'un dégradé continu : on lit plus facilement à quelle classe appartient un département
carte$classe_taux <- cut(carte$taux, breaks = c(-Inf, 0, 5, 10, 15, Inf), labels = c("aucune", "moins de 5", "5 à 10", "10 à 15", "15 ou plus"))
couleurs_taux <- c("aucune" = "#f0efeb", "moins de 5" = "#fee3b4", "5 à 10" = "#f8b05c", "10 à 15" = "#d9731c", "15 ou plus" = "#93430f")

theme_carte <- theme_void(base_family = "Arial") +
  theme(
    plot.title = element_text(face = "bold", size = 11, margin = margin(b = 4)),
    legend.position = "bottom",
    legend.title.position = "top",
    legend.title = element_text(size = 9, colour = "grey25"),
    legend.text = element_text(size = 8.5, colour = "grey25"),
    plot.margin = margin(6, 6, 6, 6)
  )

carte_taux <- ggplot(carte) +
  geom_sf(aes(fill = classe_taux), colour = "white", linewidth = 0.15) +
  scale_fill_manual(values = couleurs_taux, name = "Questions pour un million d'habitants", drop = FALSE) +
  guides(fill = guide_legend(nrow = 1, label.position = "bottom", keywidth = unit(12, "mm"), keyheight = unit(3, "mm"))) +
  labs(title = "Questions pour un million d'habitants") +
  echelle_nord(emprise, 200) +
  theme_carte +
  theme(legend.title = element_blank())

registres_carte <- couleurs_registres[c("sante", "nuisance", "biodiversite", "economie", "action_publique")]
carte_registre <- ggplot(carte) +
  geom_sf(aes(fill = registre), colour = "white", linewidth = 0.15) +
  scale_fill_manual(values = registres_carte, breaks = c(names(registres_carte), NA), labels = c(unname(noms_registres[names(registres_carte)]), "moins de 3 questions"), na.value = "#f0efeb", name = NULL) +
  guides(fill = guide_legend(nrow = 2, keywidth = unit(4, "mm"), keyheight = unit(4, "mm"))) +
  labs(title = "Registre dominant") +
  echelle_nord(emprise, 200) +
  theme_carte

part_rurale <- with(sf::st_drop_geometry(carte), round(100 * mean(densite[rank(-taux) <= 10] == "Département à prédominance rurale")))
titre <- grid::textGrob(paste0("Les départements qui posent le plus de questions par habitant sont ruraux (", part_rurale, " % des dix premiers)"), x = 0.012, hjust = 0, gp = grid::gpar(fontface = "bold", fontsize = 14))
sous_titre <- grid::textGrob("Questions écrites sur les cinq espèces, Assemblée nationale et Sénat, juin 2017 à novembre 2026, selon le département de l'auteur", x = 0.012, hjust = 0, gp = grid::gpar(fontsize = 10.5, col = "grey35"))
source_carte <- grid::textGrob("France métropolitaine. Les petits départements comptent peu de questions : la Lozère est en tête avec 2 questions. Sources : AN, Sénat, Insee, france-geojson.", x = 0.012, hjust = 0, gp = grid::gpar(fontsize = 8, col = "grey45"))

png(here("figures", "fig4_cartes.png"), width = 10, height = 6, units = "in", res = 300)
gridExtra::grid.arrange(titre, sous_titre, gridExtra::arrangeGrob(carte_taux, carte_registre, ncol = 2), source_carte, heights = c(0.06, 0.05, 0.84, 0.05))
dev.off()

# Figure 5 : taux selon le type de département et l'espèce ----------------------

pop_densite <- indicateurs |> group_by(densite) |> summarise(pop = sum(pop))

taux_densite <- corpus |>
  count(densite, espece) |>
  left_join(pop_densite, by = "densite") |>
  mutate(taux = n / pop * 1e6)

write.csv(taux_densite, here("data", "processed", "taux_par_densite.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(taux_densite)

taux_densite$type_dep <- factor(taux_densite$densite, levels = c("Département à prédominance rurale", "Département intermédiaire", "Département à prédominance urbaine"), labels = c("Rural", "Intermédiaire", "Urbain"))
ordre_especes <- names(sort(table(corpus$espece), decreasing = TRUE))
taux_densite$espece <- factor(taux_densite$espece, levels = rev(ordre_especes), labels = noms_especes[rev(ordre_especes)])

# Points reliés (dot plot de Cleveland) : l'écart entre départements ruraux et urbains se lit sur une seule ligne par espèce
ggplot(taux_densite, aes(taux, espece)) +
  geom_line(aes(group = espece), colour = "grey80", linewidth = 1.2) +
  geom_point(aes(colour = type_dep), size = 3.4) +
  scale_colour_manual(values = c(Rural = "#5b7f3a", Intermédiaire = "#b9b9b9", Urbain = "#2f3e4e"), name = NULL) +
  scale_x_continuous(labels = scales::label_number(decimal.mark = ","), expand = expansion(mult = c(0.02, 0.05))) +
  labs(
    x = "Questions pour un million d'habitants",
    y = NULL,
    title = "Le frelon préoccupe surtout les élus ruraux, les punaises de lit les élus urbains",
    subtitle = "Questions écrites rapportées à la population de chaque type de département (grille de densité Insee 2025)",
    caption = "Sources : Assemblée nationale, Sénat, Insee."
  ) +
  theme_qe() +
  theme(legend.position = "top", legend.justification = "left", legend.location = "plot", panel.grid.major.y = element_blank())
ggsave(here("figures", "fig5_densite.png"), width = 9, height = 4.2, dpi = 300)
