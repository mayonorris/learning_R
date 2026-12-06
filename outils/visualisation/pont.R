# Images du pont vers le module 6 (leçons 1.8 et 3.7).
#
# Deux versions de la même évolution du prix du maïs, de janvier à juin 2026,
# à partir des données du module 3 : à gauche avec plot(), comme dans le
# mini-projet 3.7, à droite avec ggplot2, comme au module 6.
#
# À lancer depuis la racine du dépôt :
#   Rscript outils/visualisation/pont.R
# Packages : ggplot2, scales et ragg.

library(ggplot2)

prix    <- read.csv("data/prix_marches.csv", fileEncoding = "UTF-8")
marches <- read.csv("data/marches.csv", fileEncoding = "UTF-8")
mais    <- prix[prix$produit == "Maïs", ]
mais$mois <- as.integer(substr(mais$date, 6, 7))
noms_mois <- c("janv.", "févr.", "mars", "avr.", "mai", "juin")

dossier <- "assets/visualisation"
dir.create(dossier, showWarnings = FALSE)
bleu   <- "#276DC3"
orange <- "#C2571A"

# 1. Avec plot() : le prix moyen, tous marchés confondus (étape 6 de 3.7).
moyenne <- tapply(mais$prix_fcfa_kg, mais$mois, mean, na.rm = TRUE)
ragg::agg_png(file.path(dossier, "pont-base.png"), width = 5, height = 4,
              units = "in", res = 160, pointsize = 13, background = "white")
par(mar = c(3, 4.2, 2.6, 1))
plot(moyenne, type = "b", pch = 19, col = bleu, xaxt = "n",
     main = "Prix moyen du maïs, 2026", xlab = "", ylab = "FCFA par kg")
axis(1, at = 1:6, labels = noms_mois)
invisible(dev.off())

# 2. Avec ggplot2 : un panneau par marché, la couleur pour le pays, la hausse
#    de janvier à juin écrite dans chaque panneau.
mais <- merge(mais, marches, by = "marche")
mais$panneau <- paste0(mais$marche, " (", mais$ville, ")")
ordre <- c("Adawlato (Lomé)", "Kara (Kara)", "Dantokpa (Cotonou)", "Arzèkè (Parakou)")
mais$panneau <- factor(mais$panneau, levels = ordre)
hausse <- do.call(rbind, lapply(split(mais, mais$panneau), function(d) {
  janvier <- d$prix_fcfa_kg[d$mois == 1]
  juin    <- d$prix_fcfa_kg[d$mois == 6]
  data.frame(panneau = d$panneau[1], pays = d$pays[1],
             texte = paste0("+", round((juin - janvier) / janvier * 100), "%"))
}))
hausse$panneau <- factor(hausse$panneau, levels = ordre)

# Le relevé manquant (Arzèkè, mai) reste visible : la ligne s'interrompt.
graphique <- ggplot(mais, aes(x = mois, y = prix_fcfa_kg, colour = pays)) +
  geom_line(linewidth = 1, na.rm = TRUE) +
  geom_point(size = 1.8, na.rm = TRUE) +
  geom_text(data = hausse, aes(x = 1, y = 330, label = texte),
            hjust = 0, size = 4.2, fontface = "bold", show.legend = FALSE) +
  facet_wrap(~ panneau, ncol = 2) +
  scale_x_continuous(breaks = 1:6, labels = noms_mois) +
  scale_y_continuous(labels = scales::label_number(big.mark = " ")) +
  scale_colour_manual(values = c("Togo" = bleu, "Bénin" = orange), name = NULL) +
  labs(title = "Le maïs a augmenté sur les quatre marchés",
       subtitle = "Prix du kilo, de janvier à juin 2026, en FCFA",
       x = NULL, y = NULL,
       caption = "Données fictives de l'Observatoire du Golfe") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", legend.justification = "left",
        plot.title = element_text(face = "bold"),
        plot.title.position = "plot",
        plot.caption = element_text(colour = "#56647A", size = 9),
        panel.grid.minor = element_blank(),
        panel.spacing.x = unit(1.4, "lines"),
        strip.text = element_text(face = "bold", hjust = 0),
        axis.text.x = element_text(size = 8.5))
ggsave(file.path(dossier, "pont-ggplot2.png"), graphique, device = ragg::agg_png,
       width = 5, height = 4.6, units = "in", dpi = 160, bg = "white")
