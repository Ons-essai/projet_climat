# =====================================================================
# Analyse exploratoire température / précipitations - Tunisie 2000-2025
# Nord-Centre vs Sud-Centre - NASA POWER
# =====================================================================

packages <- c("httr", "jsonlite", "dplyr", "tidyr", "lubridate", "ggplot2", "trend")
for (p in packages) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
invisible(lapply(packages, library, character.only = TRUE))

dir.create("data_brut", showWarnings = FALSE)
dir.create("resultats", showWarnings = FALSE)

# ---------------------------------------------------------------------
# 0. REGLAGES
# ---------------------------------------------------------------------
params <- c("T2M", "T2M_MAX", "PRECTOTCORR", "RH2M", "WS10M")
annee_debut <- 2000
annee_fin   <- 2025

grille <- bind_rows(
  expand.grid(lat = c(34.7, 35.9, 37.1), lon = c(8.0, 9.5, 11.0)) |>
    mutate(region = "Nord-Centre"),
  expand.grid(lat = c(30.7, 32.2, 33.7), lon = c(8.0, 9.5, 11.0)) |>
    mutate(region = "Sud-Centre")
)

couleurs <- c("Nord-Centre" = "#E4572E", "Sud-Centre" = "#17A2B8")

# ---------------------------------------------------------------------
# 1. EXTRACTION
# ---------------------------------------------------------------------
telecharger_point <- function(lat, lon) {
  fichier <- file.path("data_brut", sprintf("power_%.2f_%.2f.csv", lat, lon))
  if (file.exists(fichier)) return(read.csv(fichier, stringsAsFactors = FALSE))
  
  rep <- GET(
    "https://power.larc.nasa.gov/api/temporal/daily/point",
    query = list(
      parameters = paste(params, collapse = ","),
      community  = "AG",
      longitude  = lon,
      latitude   = lat,
      start      = paste0(annee_debut, "0101"),
      end        = paste0(annee_fin, "1231"),
      format     = "JSON"
    ),
    timeout(180)
  )
  stop_for_status(rep)
  js <- fromJSON(content(rep, "text", encoding = "UTF-8"))
  p  <- js$properties$parameter
  
  df <- data.frame(date = names(p$T2M), stringsAsFactors = FALSE)
  for (v in params) df[[v]] <- as.numeric(unlist(p[[v]][df$date]))
  df$lat <- lat
  df$lon <- lon
  write.csv(df, fichier, row.names = FALSE)
  Sys.sleep(2)
  df
}

brut <- lapply(seq_len(nrow(grille)), function(i) {
  message("Point ", i, "/", nrow(grille), " : ", grille$lat[i], ", ", grille$lon[i])
  d <- telecharger_point(grille$lat[i], grille$lon[i])
  d$region <- grille$region[i]
  d
}) |> bind_rows()

# ---------------------------------------------------------------------
# 2. NETTOYAGE ET CONTROLE QUALITE
# ---------------------------------------------------------------------
brut$date <- ymd(as.character(brut$date))

n_total       <- nrow(brut)
n_999         <- sum(brut[, params] == -999, na.rm = TRUE)
n_dates_inval <- sum(is.na(brut$date))
n_doublons    <- sum(duplicated(brut[, c("region", "lat", "lon", "date")]))

for (v in params) brut[[v]][brut[[v]] == -999] <- NA
n_na <- sapply(brut[, params], function(x) sum(is.na(x)))

stopifnot(all(brut$PRECTOTCORR >= 0, na.rm = TRUE))
stopifnot(all(brut$RH2M >= 0 & brut$RH2M <= 100, na.rm = TRUE))

qualite <- data.frame(
  indicateur = c("Observations totales", "Codes -999", "Dates invalides",
                 "Doublons", paste0("NA ", names(n_na))),
  valeur = c(n_total, n_999, n_dates_inval, n_doublons, as.integer(n_na))
)
print(qualite)
write.csv(qualite, "resultats/qualite_donnees.csv", row.names = FALSE)
cat("\nPhrase pour le poster : ",
    round(100 * sum(n_na) / (n_total * length(params)), 2),
    "% de valeurs manquantes ; ", n_doublons, " doublon(s) ; ",
    n_999, " code(s) -999 ; ", n_dates_inval, " date(s) invalide(s).\n", sep = "")

brut <- brut |> filter(!duplicated(cbind(region, lat, lon, date)))

# ---------------------------------------------------------------------
# 3. AGREGATION
# ---------------------------------------------------------------------
quotidien <- brut |>
  group_by(region, date) |>
  summarise(across(all_of(params), ~ mean(.x, na.rm = TRUE)), .groups = "drop") |>
  mutate(annee = year(date), mois = month(date))

annuel <- quotidien |>
  group_by(region, annee) |>
  summarise(
    n_jours = n(),
    T2M     = mean(T2M, na.rm = TRUE),
    T2M_MAX = mean(T2M_MAX, na.rm = TRUE),
    PREC    = sum(PRECTOTCORR, na.rm = TRUE),
    RH2M    = mean(RH2M, na.rm = TRUE),
    WS10M   = mean(WS10M, na.rm = TRUE),
    .groups = "drop"
  )

annuel <- annuel |>
  mutate(attendu = ifelse(leap_year(annee), 366, 365),
         complete = n_jours == attendu)
if (any(!annuel$complete)) {
  warning("Annees incompletes detectees :")
  print(annuel |> filter(!complete) |> select(region, annee, n_jours, attendu))
}
annuel <- annuel |> filter(complete)

mensuel <- quotidien |>
  group_by(region, annee, mois) |>
  summarise(
    T2M     = mean(T2M, na.rm = TRUE),
    T2M_MAX = mean(T2M_MAX, na.rm = TRUE),
    PREC    = sum(PRECTOTCORR, na.rm = TRUE),
    RH2M    = mean(RH2M, na.rm = TRUE),
    WS10M   = mean(WS10M, na.rm = TRUE),
    .groups = "drop"
  )

vars <- c("T2M", "T2M_MAX", "PREC", "RH2M", "WS10M")
anomalies <- mensuel |>
  group_by(region, mois) |>
  mutate(across(all_of(vars), ~ .x - mean(.x, na.rm = TRUE))) |>
  ungroup()

intra <- brut |>
  mutate(annee = year(date)) |>
  group_by(region, lat, lon, annee) |>
  summarise(T2M = mean(T2M, na.rm = TRUE), .groups = "drop") |>
  group_by(region, lat, lon) |>
  summarise(T2M_moy = mean(T2M), .groups = "drop") |>
  group_by(region) |>
  summarise(sd_entre_points = round(sd(T2M_moy), 2), .groups = "drop")
print(intra)

# ---------------------------------------------------------------------
# 4. STATISTIQUES
# ---------------------------------------------------------------------
descriptif <- annuel |>
  group_by(region) |>
  summarise(across(c(T2M, T2M_MAX, PREC, RH2M, WS10M),
                   list(moy = mean, min = min, max = max, sd = sd),
                   .names = "{.col}_{.fn}"), .groups = "drop") |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))
print(t(descriptif))
write.csv(descriptif, "resultats/descriptif.csv", row.names = FALSE)

tendance <- function(x) {
  mk <- mk.test(x)
  sn <- sens.slope(x)
  data.frame(
    pente_decennie = unname(sn$estimates) * 10,
    ic95_bas       = sn$conf.int[1] * 10,
    ic95_haut      = sn$conf.int[2] * 10,
    p_value        = mk$p.value
  )
}

tendances <- bind_rows(lapply(split(annuel, annuel$region), function(d) {
  d <- d[order(d$annee), ]
  bind_rows(lapply(c("T2M", "T2M_MAX", "PREC", "RH2M", "WS10M"), function(v) {
    cbind(variable = v, tendance(d[[v]]))
  }))
}), .id = "region") |>
  mutate(across(where(is.numeric), ~ round(.x, 3)))
print(tendances)
write.csv(tendances, "resultats/tendances_mann_kendall_sen.csv", row.names = FALSE)

n <- annuel |> filter(region == "Nord-Centre") |> arrange(annee)
s <- annuel |> filter(region == "Sud-Centre")  |> arrange(annee)
wilcox_ns <- wilcox.test(n$T2M, s$T2M, paired = TRUE)
cat("\nWilcoxon Nord vs Sud (T2M annuelle) : p =", signif(wilcox_ns$p.value, 3),
    "| ecart moyen Sud - Nord =", round(mean(s$T2M - n$T2M), 2), "C\n")

spearman_annuel <- bind_rows(lapply(split(annuel, annuel$region), function(d) {
  ct <- cor.test(d$T2M, d$PREC, method = "spearman", exact = FALSE)
  data.frame(rho = unname(ct$estimate), p_value = ct$p.value)
}), .id = "region") |> mutate(across(where(is.numeric), ~ round(.x, 3)))
print(spearman_annuel)
write.csv(spearman_annuel, "resultats/spearman_T_vs_PREC_annuel.csv", row.names = FALSE)

matrice_cor <- function(d) {
  m <- cor(d[, vars], method = "spearman", use = "pairwise.complete.obs")
  as.data.frame(as.table(m)) |> setNames(c("v1", "v2", "rho"))
}
cors <- bind_rows(lapply(split(anomalies, anomalies$region), matrice_cor), .id = "region")
write.csv(cors |> mutate(rho = round(rho, 3)),
          "resultats/correlations_anomalies_spearman.csv", row.names = FALSE)

# ---------------------------------------------------------------------
# 5. FIGURES
# ---------------------------------------------------------------------
theme_poster <- theme_minimal(base_size = 16) +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "bottom")

g1 <- ggplot(annuel, aes(annee, T2M, colour = region)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed", linewidth = 0.8) +
  scale_colour_manual(values = couleurs) +
  labs(title = "Température moyenne annuelle (T2M)",
       x = "Année", y = "Température (°C)", colour = NULL) +
  theme_poster
ggsave("resultats/fig1_temperature_annuelle.png", g1, width = 8, height = 5.5, dpi = 300)

g2 <- ggplot(mensuel, aes(factor(mois, labels = month.abb), annee, fill = T2M)) +
  geom_tile() +
  facet_wrap(~ region) +
  scale_fill_gradient2(low = "#4575B4", mid = "#FFFFBF", high = "#B2182B",
                       midpoint = median(mensuel$T2M), name = "T2M (°C)") +
  labs(title = "Température moyenne mensuelle", x = "Mois", y = "Année") +
  theme_poster + theme(legend.position = "right")
ggsave("resultats/fig2_heatmap_mensuelle.png", g2, width = 9, height = 6, dpi = 300)

g3 <- ggplot(annuel, aes(annee, PREC, colour = region)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = couleurs) +
  labs(title = "Précipitations annuelles cumulées",
       x = "Année", y = "Précipitations (mm/an)", colour = NULL) +
  theme_poster
ggsave("resultats/fig3_precipitations_annuelles.png", g3, width = 8, height = 5.5, dpi = 300)

g4 <- ggplot(cors, aes(v1, v2, fill = rho)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", rho)), size = 5) +
  facet_wrap(~ region) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                       limits = c(-1, 1), name = "Spearman") +
  labs(title = "Corrélations entre anomalies mensuelles", x = NULL, y = NULL) +
  theme_poster + theme(axis.text.x = element_text(angle = 45, hjust = 1),
                       legend.position = "right")
ggsave("resultats/fig4_correlations.png", g4, width = 10, height = 5.5, dpi = 300)

writeLines(capture.output(sessionInfo()), "resultats/sessionInfo.txt")
cat("\nTermine. Resultats dans le dossier 'resultats/'.\n")