# ------------------------------------------------------------------------------
# 02_graphiques.R
# Produit les trois graphiques du projet à partir de data/importations_propres.csv
# (créé par 01_nettoyage.R) et les enregistre dans le dossier images.
# ------------------------------------------------------------------------------

library(tidyverse)
library(scales)

donnees <- read_csv("data/importations_propres.csv", show_col_types = FALSE)

# Couleurs sobres : gris foncé pour les États-Unis, gris pâle pour les autres
bleu  <- "#2f3e52"
ambre <- "#b9bfc8"
encre <- "#2b2f38"
gris  <- "#6b7280"

# Police Times New Roman, comme le texte. Sous Windows, « serif » correspond déjà à Times.
police <- if (.Platform$OS.type == "windows") "serif" else "Times New Roman"

theme_projet <- theme_minimal(base_size = 12, base_family = police) +
  theme(
    plot.title = element_text(face = "bold", colour = encre, size = 14),
    plot.subtitle = element_text(colour = gris, margin = margin(b = 10)),
    plot.caption = element_text(colour = gris, size = 9, hjust = 0),
    axis.text = element_text(colour = gris),
    axis.title = element_text(colour = gris, size = 10),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(colour = "#e5e7eb", linewidth = 0.4),
    legend.position = "top",
    legend.justification = "left",
    legend.title = element_blank(),
    legend.text = element_text(colour = encre),
    plot.margin = margin(12, 16, 12, 12)
  )

source_sipri <- "Source : SIPRI Arms Transfers Database (données de mars 2026). Unité : millions de TIV."

# Totaux par année pour l'ensemble des alliés -----------------------------------
par_annee <- donnees |>
  group_by(annee) |>
  summarise(
    etats_unis = sum(tiv_etats_unis),
    autres = sum(tiv_autres),
    total = sum(tiv_total),
    part_etats_unis = etats_unis / total
  )

# Figure 1 : volume des importations, États-Unis et autres fournisseurs ---------
fig1 <- par_annee |>
  select(annee, `États-Unis` = etats_unis, `Autres fournisseurs` = autres) |>
  pivot_longer(-annee, names_to = "fournisseur", values_to = "tiv") |>
  mutate(fournisseur = factor(fournisseur, levels = c("Autres fournisseurs", "États-Unis"))) |>
  ggplot(aes(annee, tiv, fill = fournisseur)) +
  geom_col(width = 0.72, colour = "white", linewidth = 0.6) +
  geom_vline(xintercept = 2021.5, linetype = "dashed", colour = gris, linewidth = 0.4) +
  annotate("text", x = 2021.4, y = max(par_annee$total) * 0.97,
           label = "Invasion russe\nde l'Ukraine (2022)", hjust = 1, size = 3.3, colour = gris, lineheight = 0.9, family = police) +
  scale_fill_manual(values = c("États-Unis" = bleu, "Autres fournisseurs" = ambre),
                    breaks = c("États-Unis", "Autres fournisseurs")) +
  scale_x_continuous(breaks = 2015:2025) +
  scale_y_continuous(labels = label_number(big.mark = " "), expand = expansion(mult = c(0, 0.05))) +
  labs(
    title = NULL, subtitle = NULL,
    x = NULL, y = "Millions de TIV", caption = source_sipri
  ) +
  theme_projet

ggsave("images/fig1_volumes.png", fig1, width = 8, height = 4.8, dpi = 200, bg = "white")

# Figure 2 : part des États-Unis, année par année --------------------------------
etiquettes <- par_annee |> filter(annee %in% c(2015, 2021, 2022, 2025))

fig2 <- ggplot(par_annee, aes(annee, part_etats_unis)) +
  geom_vline(xintercept = 2021.5, linetype = "dashed", colour = gris, linewidth = 0.4) +
  geom_line(colour = bleu, linewidth = 0.9) +
  geom_point(colour = bleu, size = 2.6) +
  geom_text(data = etiquettes, aes(label = percent(part_etats_unis, accuracy = 1, suffix = " %")),
            vjust = -1.1, size = 3.5, colour = encre, family = police) +
  annotate("text", x = 2021.4, y = 0.12, label = "Invasion russe\nde l'Ukraine (2022)",
           hjust = 1, size = 3.3, colour = gris, lineheight = 0.9, family = police) +
  scale_x_continuous(breaks = 2015:2025) +
  scale_y_continuous(labels = label_percent(suffix = " %"), limits = c(0, 1), expand = expansion(mult = c(0, 0.02))) +
  labs(
    title = NULL, subtitle = NULL,
    x = NULL, y = NULL, caption = source_sipri
  ) +
  theme_projet

ggsave("images/fig2_part_etats_unis.png", fig2, width = 8, height = 4.6, dpi = 200, bg = "white")

# Figure 3 : part des États-Unis par pays, avant et après 2022 -------------------
# On garde les pays qui ont importé au moins 200 millions de TIV sur la période,
# pour éviter qu'un seul petit contrat change la part du tout au tout.
par_pays <- donnees |>
  group_by(pays, periode) |>
  summarise(part = sum(tiv_etats_unis) / sum(tiv_total),
            total = sum(tiv_total), .groups = "drop") |>
  group_by(pays) |>
  filter(sum(total) >= 200, all(total > 0)) |>
  ungroup() |>
  mutate(periode = if_else(str_starts(periode, "2015"), "Avant (2015-2021)", "Après (2022-2025)"))

ordre <- par_pays |> filter(periode == "Après (2022-2025)") |> arrange(part) |> pull(pays)

pays_fr <- c(
  "Albania" = "Albanie", "Belgium" = "Belgique", "Bulgaria" = "Bulgarie", "Croatia" = "Croatie",
  "Czechia" = "Tchéquie", "Denmark" = "Danemark", "Estonia" = "Estonie", "Finland" = "Finlande",
  "France" = "France", "Germany" = "Allemagne", "Greece" = "Grèce", "Hungary" = "Hongrie",
  "Italy" = "Italie", "Latvia" = "Lettonie", "Lithuania" = "Lituanie", "Luxembourg" = "Luxembourg",
  "Montenegro" = "Monténégro", "Netherlands" = "Pays-Bas", "North Macedonia" = "Macédoine du Nord",
  "Norway" = "Norvège", "Poland" = "Pologne", "Portugal" = "Portugal", "Romania" = "Roumanie",
  "Slovakia" = "Slovaquie", "Slovenia" = "Slovénie", "Spain" = "Espagne", "Sweden" = "Suède",
  "Turkiye" = "Türkiye", "United Kingdom" = "Royaume-Uni"
)

largeur <- par_pays |>
  select(pays, periode, part) |>
  pivot_wider(names_from = periode, values_from = part)

fig3 <- par_pays |>
  mutate(pays = factor(pays, levels = ordre)) |>
  ggplot(aes(part, pays)) +
  geom_segment(data = largeur |> mutate(pays = factor(pays, levels = ordre)),
               aes(x = `Avant (2015-2021)`, xend = `Après (2022-2025)`, y = pays, yend = pays),
               inherit.aes = FALSE, colour = "#dde1e6", linewidth = 1.1) +
  geom_point(aes(colour = periode), size = 3.2) +
  scale_colour_manual(values = c("Avant (2015-2021)" = ambre, "Après (2022-2025)" = bleu),
                      breaks = c("Avant (2015-2021)", "Après (2022-2025)")) +
  scale_x_continuous(labels = label_percent(suffix = " %"), limits = c(0, 1)) +
  scale_y_discrete(labels = pays_fr) +
  labs(
    title = NULL, subtitle = NULL,
    x = NULL, y = NULL, caption = source_sipri
  ) +
  theme_projet +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "#e5e7eb", linewidth = 0.4))

ggsave("images/fig3_par_pays.png", fig3, width = 8, height = 7.5, dpi = 200, bg = "white")
