# Production de cacao, prix mondial et climat en Côte d'Ivoire, 1994-2024.
# À exécuter depuis la racine du projet : Rscript scripts/analyse.R

library(tidyverse)
library(tseries)
library(lmtest)
library(sandwich)

cacao <- read_csv("data/cacao.csv", show_col_types = FALSE) %>%
  mutate(production = log(production_tonnes), prix = log(prix_mondial_usd_kg),
         temperature = temperature_ecart_c, pluie = precipitations_mm / 100,
         tendance = annee - min(annee))

# 1. Stationnarité ------------------------------------------------------------

p_adf <- function(x) suppressWarnings(adf.test(x)$p.value)

stationnarite <- tibble(
  serie = c("Production", "Prix mondial", "Température", "Précipitations"),
  niveau = map_dbl(list(cacao$production_tonnes, cacao$prix_mondial_usd_kg,
                        cacao$temperature_ecart_c, cacao$precipitations_mm), p_adf)
)
cat("\nTest de Dickey-Fuller augmenté, p-valeurs en niveau\n")
print(stationnarite)

cointegration <- suppressWarnings(po.test(as.matrix(cacao[c("production", "prix", "temperature", "pluie")])))
cat("\nTest de cointégration de Phillips-Ouliaris, p-valeur :", round(cointegration$p.value, 2), "(0,15 ou plus)\n")

# 2. Trois spécifications -----------------------------------------------------

variations <- cacao %>%
  mutate(across(c(production, prix, temperature, pluie), ~ .x - lag(.x))) %>%
  slice(-1)

modeles <- list(
  "Niveaux" = lm(production ~ prix + temperature + pluie, cacao),
  "Niveaux avec tendance" = lm(production ~ prix + temperature + pluie + tendance, cacao),
  "Variations annuelles" = lm(production ~ prix + temperature + pluie, variations)
)

# Écarts types robustes à l'autocorrélation (Newey-West).
coefficients <- imap_dfr(modeles, function(modele, nom) {
  test <- coeftest(modele, vcov = NeweyWest(modele))
  intervalle <- coefci(modele, vcov = NeweyWest(modele))
  tibble(modele = nom, variable = rownames(test), estimation = test[, 1],
         bas = intervalle[, 1], haut = intervalle[, 2], p = test[, 4])
})
cat("\nCoefficients, écarts types de Newey-West\n")
print(mutate(coefficients, across(where(is.numeric), ~ round(.x, 3))), n = 20)

qualite <- imap_dfr(modeles, ~ tibble(
  modele = .y, r2_ajuste = summary(.x)$adj.r.squared,
  p_fisher = pf(summary(.x)$fstatistic[1], summary(.x)$fstatistic[2],
                summary(.x)$fstatistic[3], lower.tail = FALSE),
  p_breusch_pagan = bptest(.x)$p.value, durbin_watson = dwtest(.x)$statistic,
  p_durbin_watson = dwtest(.x)$p.value))
cat("\nQualité des modèles\n")
print(mutate(qualite, across(where(is.numeric), ~ round(.x, 4))))

cat("\nR² ajusté de la tendance seule :",
    round(summary(lm(production ~ tendance, cacao))$adj.r.squared, 3), "\n")

# 3. Sensibilité à l'année 2015 -----------------------------------------------

sensibilite <- cacao %>%
  mutate(production = if_else(annee == 2015, log(1796000), production))
niveau <- lm(production ~ prix + temperature + pluie + tendance, sensibilite)
variation <- lm(production ~ prix + temperature + pluie, sensibilite %>%
  mutate(across(c(production, prix, temperature, pluie), ~ .x - lag(.x))) %>% slice(-1))
cat("\nAvec 1 796 000 tonnes en 2015, effet de la température\n")
cat("  avec tendance :", round(coef(niveau)["temperature"], 3), "p =",
    round(coeftest(niveau, vcov = NeweyWest(niveau))["temperature", 4], 3), "\n")
cat("  en variations :", round(coef(variation)["temperature"], 3), "p =",
    round(coeftest(variation, vcov = NeweyWest(variation))["temperature", 4], 3), "\n")

# 4. Figures ------------------------------------------------------------------

vert <- "#2F6B4F"
ocre <- "#B5652B"
police <- Sys.getenv("POLICE", "")
dossier <- Sys.getenv("SORTIE", "figures")
format <- if (dossier == "figures") "png" else "pdf"

theme_set(
  theme_minimal(base_size = 11, base_family = police) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "grey92", linewidth = .3),
          axis.title = element_text(colour = "grey35", size = rel(.9)),
          strip.text = element_text(hjust = 0, size = rel(.95)))
)
enregistrer <- function(graphe, nom, largeur, hauteur) {
  ggsave(file.path(dossier, paste0(nom, ".", format)), graphe, width = largeur, height = hauteur,
         dpi = 170, bg = "white", device = if (format == "pdf") cairo_pdf else NULL)
}

series <- cacao %>%
  transmute(annee,
            "Production (millions de tonnes)" = production_tonnes / 1e6,
            "Prix mondial (dollars par kg)" = prix_mondial_usd_kg,
            "Écart de température (°C)" = temperature_ecart_c,
            "Précipitations (mm)" = precipitations_mm) %>%
  pivot_longer(-annee) %>%
  mutate(name = fct_inorder(name)) %>%
  ggplot(aes(annee, value)) +
  geom_line(colour = vert, linewidth = .7) +
  facet_wrap(~name, scales = "free_y") +
  scale_y_continuous(labels = scales::label_number(decimal.mark = ",", big.mark = "\u202f")) +
  labs(x = NULL, y = NULL)
enregistrer(series, "series", 7, 4.2)

effet <- coefficients %>%
  filter(variable == "temperature") %>%
  mutate(across(c(estimation, bas, haut), ~ 100 * (exp(.x) - 1)), modele = fct_rev(fct_inorder(modele))) %>%
  ggplot(aes(estimation, modele)) +
  geom_vline(xintercept = 0, colour = "grey60", linewidth = .4) +
  geom_segment(aes(x = bas, xend = haut, yend = modele), colour = ocre, linewidth = .8) +
  geom_point(colour = ocre, size = 2.6) +
  geom_text(aes(label = paste0("+", round(estimation), " %")), vjust = -1, size = 3.4, family = police) +
  scale_x_continuous(labels = scales::label_number(suffix = " %")) +
  labs(x = "Production associée à un degré de plus, intervalle à 95 %", y = NULL)
enregistrer(effet, "effet_temperature", 6.6, 2.5)
