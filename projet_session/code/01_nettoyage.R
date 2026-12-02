# ------------------------------------------------------------------------------
# 01_nettoyage.R
# Lit les deux fichiers téléchargés de la base de données SIPRI sur les
# transferts d'armes et les transforme en un seul tableau propre.
#
# Entrées (dossier data) :
#   importations_total.csv       importations de chaque allié, tous fournisseurs
#   importations_etats-unis.csv  importations de chaque allié, fournisseur = États-Unis
# Sortie :
#   data/importations_propres.csv  une ligne par pays et par année
#
# Unité : millions de valeurs indicatives de tendance (TIV) de SIPRI.
# ------------------------------------------------------------------------------

library(tidyverse)

# Fonction de lecture d'un fichier SIPRI ---------------------------------------
# Les fichiers SIPRI commencent par 9 lignes de notes. Le vrai tableau commence
# à la ligne « Recipient,2015,2016,... ». On le repère automatiquement.
lire_sipri <- function(chemin, nom_valeur) {
  lignes <- read_lines(chemin)
  debut <- which(str_starts(lignes, "Recipient"))[1]

  read_csv(chemin, skip = debut - 1, col_types = cols(.default = "c"),
           show_col_types = FALSE) |>
    rename(pays = Recipient) |>
    # On enlève les lignes de total et les lignes vides
    filter(!is.na(pays), pays != "", !str_starts(pays, "Total")) |>
    # On garde seulement les colonnes d'années (2015 à 2025)
    select(pays, matches("^\\d{4}$")) |>
    # Format long : une ligne par pays et par année
    pivot_longer(-pays, names_to = "annee", values_to = nom_valeur) |>
    mutate(
      annee = as.integer(annee),
      # Case vide chez SIPRI = aucune livraison, donc 0
      # « 0 » chez SIPRI = entre 0 et 0,5 million de TIV, on garde 0
      "{nom_valeur}" := parse_number(.data[[nom_valeur]]) |> replace_na(0)
    )
}

total <- lire_sipri("data/importations_total.csv", "tiv_total")
etats_unis <- lire_sipri("data/importations_etats-unis.csv", "tiv_etats_unis")

# Jointure des deux tableaux ---------------------------------------------------
# left_join garde tous les pays du fichier total. Un pays absent du fichier
# américain (le Luxembourg) n'a rien acheté aux États-Unis : on met 0.
donnees <- total |>
  left_join(etats_unis, by = c("pays", "annee")) |>
  mutate(
    tiv_etats_unis = replace_na(tiv_etats_unis, 0),
    tiv_autres = tiv_total - tiv_etats_unis,
    periode = if_else(annee <= 2021, "2015-2021 (avant)", "2022-2025 (après)")
  )

# Contrôle : les achats aux États-Unis ne peuvent pas dépasser le total
stopifnot(all(donnees$tiv_etats_unis <= donnees$tiv_total + 1))

write_csv(donnees, "data/importations_propres.csv")
