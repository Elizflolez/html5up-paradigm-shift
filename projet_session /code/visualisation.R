# =============================================================
#  Étape 3 : Analyse et visualisation des données OSF
#  Projet de session POL-6078 - Elizabeth Florez
#
#  Lit les CSV produits par collecte_osf.R, calcule quelques
#  indicateurs et produit 3 graphiques (ggplot2), enregistrés
#  dans projet_session/images/. Le graphique principal est aussi
#  copié sous projet_session/projet.png (aperçu pour le site).
#
#  Ce script est appelé automatiquement par projet.Rmd, mais il
#  peut aussi être lancé seul :
#    source("projet_session/code/visualisation.R")
# =============================================================

for (p in c("ggplot2", "scales")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(ggplot2)
library(scales)

base <- if (dir.exists("projet_session")) "projet_session" else "."
dir.create(file.path(base, "images"), showWarnings = FALSE)

f_prepub  <- file.path(base, "data", "osf_prepublications.csv")
f_preinsc <- file.path(base, "data", "osf_preinscriptions.csv")
if (!file.exists(f_prepub) || !file.exists(f_preinsc)) {
  stop("Données introuvables : lancez d'abord code/collecte_osf.R")
}

prepub  <- read.csv(f_prepub,  encoding = "UTF-8")
preinsc <- read.csv(f_preinsc, encoding = "UTF-8")
prepub  <- prepub[!is.na(prepub$n), ]
preinsc <- preinsc[!is.na(preinsc$n), ]

# Ordre d'affichage et couleurs (bleu = psychologie, pour la faire ressortir)
ordre <- c("PsyArXiv", "SocArXiv", "EdArXiv", "OSF Preprints")
prepub$nom <- factor(prepub$nom, levels = ordre)
couleurs <- c("PsyArXiv" = "#1F4E79", "SocArXiv" = "#E07A5F",
              "EdArXiv" = "#81B29A", "OSF Preprints" = "#9A8C98")

theme_projet <- theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", colour = "#1F4E79"),
        plot.caption = element_text(colour = "grey45", size = 9),
        legend.position = "bottom", panel.grid.minor = element_blank())

source_txt <- paste0("Source : API publique d'OSF (api.osf.io), collecte du ",
                     unique(prepub$date_collecte)[1], ".")

# ---------- Indicateurs ----------
# Total de prépublications par serveur sur toute la période
totaux <- aggregate(n ~ nom, data = prepub, sum)
totaux$part <- totaux$n / sum(totaux$n)
totaux <- totaux[order(-totaux$n), ]

# Part annuelle de chaque serveur dans l'ensemble des prépublications
total_annee <- aggregate(n ~ annee, data = prepub, sum)
names(total_annee)[2] <- "total"
prepub <- merge(prepub, total_annee, by = "annee")
prepub$part <- prepub$n / prepub$total

# Croissance des préinscriptions entre la première et la dernière année
# (seulement si la collecte des préinscriptions a fonctionné)
a_preinsc <- nrow(preinsc) >= 2
if (a_preinsc) {
  premiere <- preinsc$n[preinsc$annee == min(preinsc$annee)]
  derniere <- preinsc$n[preinsc$annee == max(preinsc$annee)]
  facteur_preinsc <- derniere / premiere
}
# Croissance des prépublications (tous serveurs) entre 2017 et la dernière année
tot_debut <- total_annee$total[total_annee$annee == 2017]
tot_fin   <- total_annee$total[total_annee$annee == max(total_annee$annee)]
facteur_prepub <- tot_fin / tot_debut

# Rapport PsyArXiv / SocArXiv sur toute la période
rapport_psy_soc <- totaux$n[totaux$nom == "PsyArXiv"] /
                   totaux$n[totaux$nom == "SocArXiv"]

# ---------- Graphique 1 : prépublications par année ----------
g1 <- ggplot(prepub, aes(annee, n, colour = nom)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  scale_colour_manual(values = couleurs, name = NULL) +
  scale_x_continuous(breaks = unique(prepub$annee)) +
  scale_y_continuous(labels = label_number(big.mark = " ")) +
  labs(title = "Prépublications déposées par année sur les serveurs d'OSF",
       x = NULL, y = "Nombre de prépublications", caption = source_txt) +
  theme_projet

# ---------- Graphique 2 : part de chaque discipline ----------
g2 <- ggplot(prepub, aes(annee, part, fill = nom)) +
  geom_area(alpha = 0.9, colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = couleurs, name = NULL) +
  scale_x_continuous(breaks = unique(prepub$annee)) +
  scale_y_continuous(labels = label_percent()) +
  labs(title = "Répartition des prépublications entre les serveurs",
       x = NULL, y = "Part du total annuel", caption = source_txt) +
  theme_projet

# ---------- Graphique 3 : préinscriptions par année ----------
g3 <- NULL
if (a_preinsc) g3 <- ggplot(preinsc, aes(factor(annee), n)) +
  geom_col(fill = "#1F4E79", width = 0.7) +
  geom_text(aes(label = format(n, big.mark = " ")), vjust = -0.4, size = 3.5) +
  scale_y_continuous(labels = label_number(big.mark = " "),
                     expand = expansion(mult = c(0, 0.08))) +
  labs(title = "Préinscriptions publiques enregistrées sur OSF par année",
       x = NULL, y = "Nombre de préinscriptions", caption = source_txt) +
  theme_projet

# ---------- Sauvegarde ----------
ggsave(file.path(base, "images", "prepublications_annee.png"), g1, width = 9, height = 5.5, dpi = 150, bg = "white")
ggsave(file.path(base, "images", "part_disciplines.png"),      g2, width = 9, height = 5.5, dpi = 150, bg = "white")
if (a_preinsc) ggsave(file.path(base, "images", "preinscriptions_annee.png"), g3, width = 9, height = 5.5, dpi = 150, bg = "white")
# Aperçu utilisé par la carte « Projet de session » du site
ggsave(file.path(base, "projet.png"), g1, width = 9, height = 5.5, dpi = 120, bg = "white")
