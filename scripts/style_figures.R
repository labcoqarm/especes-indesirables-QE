# style_figures.R
# Thème et couleurs communs aux figures, d'après les thèmes ggplot de Cédric Scherer et les conseils de Datawrapper :
# titre qui donne le résultat, aligné à gauche sur toute la figure, grille légère, pas de gris par défaut de ggplot

# Arial déclarée pour les PNG sous Windows, qui ne connaissent sinon que « sans », « serif » et « mono »
if (.Platform$OS.type == "windows") windowsFonts(Arial = windowsFont("Arial"))

library(ggplot2)

theme_qe <- function(base_size = 11) {
  theme_minimal(base_size = base_size, base_family = "Arial") +
    theme(
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_text(face = "bold", size = rel(1.25), margin = margin(b = 4)),
      plot.subtitle = element_text(colour = "grey35", margin = margin(b = 12)),
      plot.caption = element_text(colour = "grey45", size = rel(0.8), hjust = 0, margin = margin(t = 10)),
      strip.text = element_text(face = "bold", hjust = 0, size = rel(0.95)),
      axis.text = element_text(colour = "grey30"),
      axis.title = element_text(colour = "grey30", size = rel(0.9)),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "grey90", linewidth = 0.3),
      legend.title = element_text(size = rel(0.9)),
      plot.margin = margin(12, 14, 8, 12),
      plot.background = element_rect(fill = "white", colour = NA)
    )
}

# Une couleur par espèce, reprise dans toutes les figures
couleurs_especes <- c(
  frelon_asiatique = "#c77c1e",
  moustique_tigre = "#2f6f8f",
  punaises_de_lit = "#9c3d54",
  chenille_processionnaire = "#5b7f3a",
  rats = "#6b6b6b"
)

noms_especes <- c(
  moustique_tigre = "Moustique tigre",
  frelon_asiatique = "Frelon asiatique",
  rats = "Rats",
  punaises_de_lit = "Punaises de lit",
  chenille_processionnaire = "Chenille processionnaire"
)

# Registres : couleurs sourdes, distinctes pour les daltoniens les plus courants, gris pour les cas non tranchés
couleurs_registres <- c(
  sante = "#2f6f8f",
  nuisance = "#c4572f",
  biodiversite = "#5b8c4a",
  economie = "#d9a441",
  action_publique = "#7b6a9c",
  mixte = "#b8b8b8",
  aucun = "#e3e3e3"
)

noms_registres <- c(
  sante = "Santé",
  nuisance = "Nuisance",
  biodiversite = "Biodiversité",
  economie = "Économie",
  action_publique = "Action publique",
  mixte = "Mixte (égalité)",
  aucun = "Aucun terme"
)
