# =============================================================
#  Étape 2 : Collecte de données via l'API publique d'OSF
#  Projet de session POL-6078 - Elizabeth Florez
#
#  Ce script interroge l'API d'OSF (https://api.osf.io/v2/) pour
#  compter, par année :
#    1) les prépublications déposées sur 4 serveurs hébergés par OSF
#       (PsyArXiv, SocArXiv, EdArXiv, OSF Preprints);
#    2) les préinscriptions (registrations) publiques sur OSF.
#  Aucun compte ni clé d'API n'est nécessaire.
#
#  Utilisation (dans la console R de Positron, à la racine du dépôt) :
#    source("projet_session/code/collecte_osf.R")
#  Résultat : projet_session/data/osf_prepublications.csv
#             projet_session/data/osf_preinscriptions.csv
# =============================================================

# Installer les paquets au besoin
for (p in c("httr", "jsonlite")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(httr)
library(jsonlite)

# Le script fonctionne qu'on le lance depuis la racine du dépôt
# ou depuis le dossier projet_session
base <- if (dir.exists("projet_session")) "projet_session" else "."
dir.create(file.path(base, "data"), showWarnings = FALSE)

# ---------- Paramètres ----------
annees <- 2016:2025   # années complètes seulement

serveurs <- data.frame(
  serveur    = c("psyarxiv", "socarxiv", "edarxiv", "osf"),
  nom        = c("PsyArXiv", "SocArXiv", "EdArXiv", "OSF Preprints"),
  discipline = c("Psychologie", "Sciences sociales", "Éducation", "Multidisciplinaire")
)

# ---------- Fonction utilitaire ----------
# Demande une seule page de résultats (page[size]=1) et lit le
# nombre total d'éléments renvoyé par l'API.
compter <- function(url, essais = 3) {
  # Les crochets doivent être encodés dans l'adresse
  url_enc <- gsub("\\]", "%5D", gsub("\\[", "%5B", url))
  for (k in seq_len(essais)) {
    rep <- tryCatch(GET(url_enc, user_agent("POL-6078 projet etudiant"), timeout(60)),
                    error = function(e) NULL)
    code <- if (is.null(rep)) "aucune réponse" else status_code(rep)
    if (identical(code, 200L)) break
    # 429 = trop de requêtes : on attend avant de réessayer
    attente <- if (identical(code, 429L)) 30 else 3
    message("  Code ", code, " (essai ", k, "/", essais, "), nouvel essai dans ", attente, " s")
    Sys.sleep(attente)
  }
  if (!identical(code, 200L)) {
    message("  Échec (code ", code, ") : ", url)
    return(NA_integer_)
  }
  contenu <- fromJSON(content(rep, as = "text", encoding = "UTF-8"))
  total <- contenu$links$meta$total
  if (is.null(total)) total <- contenu$meta$total
  Sys.sleep(1)   # On reste poli envers le serveur d'OSF
  as.integer(total)
}

# ---------- 1) Prépublications par serveur et par année ----------
message("Collecte des prépublications...")
prepub <- expand.grid(annee = annees, serveur = serveurs$serveur,
                      stringsAsFactors = FALSE)
prepub$n <- NA_integer_

for (i in seq_len(nrow(prepub))) {
  a <- prepub$annee[i]; s <- prepub$serveur[i]
  url <- paste0(
    "https://api.osf.io/v2/preprints/?page[size]=1",
    "&filter[provider]=", s,
    "&filter[date_created][gte]=", a, "-01-01",
    "&filter[date_created][lt]=", a + 1, "-01-01"
  )
  prepub$n[i] <- compter(url)
  message("  ", s, " ", a, " : ", prepub$n[i])
}
prepub <- merge(prepub, serveurs, by = "serveur")
prepub <- prepub[order(prepub$serveur, prepub$annee), ]

# ---------- 2) Préinscriptions publiques par année ----------
message("Collecte des préinscriptions...")
preinsc <- data.frame(annee = annees, n = NA_integer_)
for (i in seq_along(annees)) {
  a <- annees[i]
  # On essaie d'abord la date d'enregistrement, puis la date de création
  # si l'API refuse ce filtre
  for (champ in c("date_registered", "date_created")) {
    url <- paste0(
      "https://api.osf.io/v2/registrations/?page[size]=1",
      "&filter[", champ, "][gte]=", a, "-01-01",
      "&filter[", champ, "][lt]=", a + 1, "-01-01"
    )
    preinsc$n[i] <- compter(url, essais = 2)
    if (!is.na(preinsc$n[i])) break
  }
  message("  ", a, " : ", preinsc$n[i])
}

# ---------- Sauvegarde ----------
date_collecte <- format(Sys.Date())
prepub$date_collecte  <- date_collecte
preinsc$date_collecte <- date_collecte

write.csv(prepub,  file.path(base, "data", "osf_prepublications.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(preinsc, file.path(base, "data", "osf_preinscriptions.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

message("Terminé! Données enregistrées dans ", file.path(base, "data"))
