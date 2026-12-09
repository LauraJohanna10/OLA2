# Pakker =======================================================================

library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(dkstat)


# Dataudtræk ============================================================

# Hent månedlige forbrugerforventninger ----------------------------------------.

FORV1_filtre <- list(
  INDIKATOR = "*",
  Tid = "*"
)

forbrugertillid_maaned <- dst_get_data(
  table = "FORV1",
  query = FORV1_filtre,
  lang = "da"
)

# Behold den danske kalenderdato, når DST's datoer konverteres til Date.
forbrugertillid_maaned$TID <- as.Date(
  forbrugertillid_maaned$TID,
  tz = "Europe/Copenhagen"
)

# Giv hver måned kvartalets startdato ------------------------------------------.

forbrugertillid_med_kvartal <- forbrugertillid_maaned
aar <- format(forbrugertillid_maaned$TID, "%Y")
maaned <- as.integer(format(forbrugertillid_maaned$TID, "%m"))
kvartalsmaaned <- c(1, 4, 7, 10)[(maaned - 1) %/% 3 + 1]

forbrugertillid_med_kvartal$TID <- as.Date(
  sprintf("%s-%02d-01", aar, kvartalsmaaned)
)

# Beregn gennemsnittet af de tilgængelige måneder i hvert kvartal.
forbrugertillid_kvartal <- aggregate(
  value ~ INDIKATOR + TID,
  data = forbrugertillid_med_kvartal,
  FUN = mean,
  na.rm = TRUE,
  na.action = na.pass
)

# Giv hver indikator sin egen kolonne.
forbrugertillid_bred <- pivot_wider(
  forbrugertillid_kvartal,
  names_from = INDIKATOR,
  values_from = value
)

forbrugertillid_bred <- arrange(forbrugertillid_bred, TID)

# Giv de indikatorer, vi bruger, korte navne.
forbrugertillid_bred <- rename(
  forbrugertillid_bred,
  DST_FTI = `F1 Forbrugertillidsindikatoren`,
  familie_nu = `F2 Familiens økonomiske situation i dag, sammenlignet med for et år siden`,
  danmark_nu = `F4 Danmarks økonomiske situation i dag, sammenlignet med for et år siden`,
  koeb_nu = `F9 Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket`,
  koeb_naeste_12_maaneder =
    `F10 Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr.`
)

# Tjek, hvor mange måneder der indgår i det seneste kvartal.
seneste_fti_kvartal <- max(forbrugertillid_bred$TID)

antal_maaneder_senest <- length(unique(
  forbrugertillid_maaned$TID[
    forbrugertillid_med_kvartal$TID == seneste_fti_kvartal
  ]
))

note_seneste_kvartal <- if (antal_maaneder_senest < 3) {
  paste0("Seneste kvartal er foreløbigt (", antal_maaneder_senest, " af 3 måneder).")
} else {
  "Kvartalsvise værdier."
}

# Skriv år og kvartal på figurerne.
kvartalsnavn <- function(dato) {
  kvartal <- (as.integer(format(dato, "%m")) - 1) %/% 3 + 1
  paste0(format(dato, "%Y"), "Q", kvartal)
}

# Hent kvartalsforbrug i kædede priser til analyse af realvækst ----------------.

NKHC021_filtre <- list(
  FORMAAAL = "*",
  PRISENHED = "2020-priser, kædede værdier",
  SÆSON = "Sæsonkorrigeret",
  Tid = "*"
)

forbrug_kvartal <- dst_get_data(
  table = "NKHC021",
  query = NKHC021_filtre,
  lang = "da"
)

# Fjern formålskoden foran navnet, og behold de tre kolonner, vi skal bruge.
forbrug_kvartal$FORMAAAL <- substring(forbrug_kvartal$FORMAAAL, 5)
forbrug_kvartal <- select(forbrug_kvartal, TID, FORMAAAL, forbrug_mio_kr = value)

# Hent årsforbrug i løbende priser til sammenligning af beløb --------------------

NAHC021_filtre <- list(
  FORMAAAL = "*",
  PRISENHED = "Løbende priser",
  Tid = "*"
)

forbrug_aar <- dst_get_data(
  table = "NAHC021",
  query = NAHC021_filtre,
  lang = "da"
)

forbrug_aar$FORMAAAL <- substring(forbrug_aar$FORMAAAL, 5)
forbrug_aar <- select(forbrug_aar, TID, FORMAAAL, forbrug_mio_kr = value)


# Opgave 4.1 Forbrugertillid over tid ==========================================

# Afgræns data til 1996 og frem ------------------------------------------------.

forbrugertillid_fra_1996 <- filter(
  forbrugertillid_bred,
  TID >= as.Date("1996-01-01")
)

# Find kvartalerne med højest og lavest forbrugertillid.
slice_max(forbrugertillid_fra_1996, DST_FTI, n = 1)
slice_min(forbrugertillid_fra_1996, DST_FTI, n = 1)

# Markér de perioder, der er fremhævet i den oprindelige figur -----------------.

kriseperioder <- data.frame(
  start = as.Date(c("2001-03-01", "2007-06-01", "2020-02-01",
                    "2021-10-01", "2024-09-01")),
  slut = as.Date(c("2003-03-01", "2009-06-01", "2020-07-01",
                   "2023-06-01", "2025-06-01")),
  label = c("IT-boblen", "Finanskrisen", "Covid-19",
            "Energi- og\ninflationskrise", "Ny amerikansk\npræsident"),
  y_pos = c(22, 22, 22, 16, 22)
)

perioder_med_fremgang <- data.frame(
  start = as.Date(c("1997-01-01", "2005-06-01", "2014-02-01")),
  slut = as.Date(c("2000-01-01", "2007-06-01", "2016-07-01")),
  label = c("Faldende ledighed\nog god vækst",
            "Boligpriser der\nsteg voldsomt",
            "Lav rente og\nstigende boligpriser"),
  y_pos = c(-22, -22, -22)
)

# Vis DST's indikator med kvartal på x-aksen -----------------------------------.

ggplot(forbrugertillid_fra_1996, aes(x = TID, y = DST_FTI)) +
  geom_rect(
    data = kriseperioder,
    aes(xmin = start, xmax = slut, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE, fill = "#DEEAF6", alpha = 0.4
  ) +
  geom_rect(
    data = perioder_med_fremgang,
    aes(xmin = start, xmax = slut, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE, fill = "#E2EFD9", alpha = 0.4
  ) +
  geom_text(
    data = kriseperioder,
    aes(x = start + (slut - start) / 2, y = y_pos, label = label),
    inherit.aes = FALSE, size = 3, lineheight = 1
  ) +
  geom_text(
    data = perioder_med_fremgang,
    aes(x = start + (slut - start) / 2, y = y_pos, label = label),
    inherit.aes = FALSE, size = 3, lineheight = 1
  ) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(linewidth = 1.08) +
  scale_x_date(date_breaks = "2 years", labels = kvartalsnavn) +
  labs(
    title = "DST's forbrugertillidsindikator siden 1996",
    subtitle = note_seneste_kvartal,
    x = "Kvartal",
    y = "DST-FTI (nettotal)",
    caption = "Kilde: Danmarks Statistik, tabel FORV1."
  ) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Vis de måneder og værdier, udtræk har for DST-FTI i 2026Q4.
forbrugertillid_maaned %>%
  filter(
    INDIKATOR == "F1 Forbrugertillidsindikatoren",
    TID >= as.Date("2026-10-01"),
    TID < as.Date("2027-01-01")
  ) %>%
  select(TID, value)

# Opgave 4.2 Holdning til køb af større forbrugsgoder ==========================

# Beregn gennemsnittet for underspørgsmålet fra 2000 og frem -------------------.

forbrugertillid_fra_2000 <- filter(
  forbrugertillid_bred,
  TID >= as.Date("2000-01-01")
)

gennemsnit_koeb_nu <- mean(forbrugertillid_fra_2000$koeb_nu, na.rm = TRUE)

gennemsnit_koeb_nu
summary(forbrugertillid_fra_2000$koeb_nu)

# Vis udviklingen og markér gennemsnittet med en stiplet linje -----------------.

ggplot(forbrugertillid_fra_2000, aes(x = TID, y = koeb_nu)) +
  geom_hline(yintercept = 0) +
  geom_hline(
    yintercept = gennemsnit_koeb_nu,
    colour = "red", linetype = "dashed"
  ) +
  annotate(
    "text",
    x = seneste_fti_kvartal,
    y = gennemsnit_koeb_nu + 2,
    label = "Gennemsnit",
    colour = "red", hjust = 1, size = 3.5
  ) +
  geom_line(linewidth = 1.08) +
  scale_x_date(date_breaks = "2 years", labels = kvartalsnavn) +
  labs(
    title = "Er det fordelagtigt at købe større forbrugsgoder nu?",
    subtitle = note_seneste_kvartal,
    x = "Kvartal",
    y = "Nettotal",
    caption = "Kilde: Danmarks Statistik, tabel FORV1."
  ) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Sammenlign underspørgsmålet med den samlede forbrugertillid ------------------.

ggplot(forbrugertillid_fra_2000, aes(x = TID)) +
  geom_line(
    aes(y = DST_FTI, colour = "Forbrugertillidsindikatoren"),
    linewidth = 1.08
  ) +
  geom_line(
    aes(y = koeb_nu, colour = "Fordelagtigt at købe større forbrugsgoder"),
    linewidth = 1.08
  ) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_x_date(date_breaks = "2 years", labels = kvartalsnavn) +
  scale_colour_manual(values = c(
    "Forbrugertillidsindikatoren" = "#BDD3E8",
    "Fordelagtigt at købe større forbrugsgoder" = "#C5DDB3"
  )) +
  labs(
    title = "Forbrugertillid og holdning til større køb siden 2000",
    subtitle = note_seneste_kvartal,
    x = "Kvartal",
    y = "Nettotal",
    colour = NULL,
    caption = "Kilde: Danmarks Statistik, tabel FORV1."
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )


# Opgave 4.3 Forbrug fordelt på 15 grupper =====================================.

# Find, hvad husholdningerne brugte flest penge på i det seneste år ------------.

seneste_aarsdato <- max(forbrug_aar$TID[!is.na(forbrug_aar$forbrug_mio_kr)])

forbrug_i_alt <- forbrug_aar$forbrug_mio_kr[
  forbrug_aar$TID == seneste_aarsdato &
    forbrug_aar$FORMAAAL == "I alt"
]

forbrug_seneste_aar <- filter(
  forbrug_aar,
  TID == seneste_aarsdato,
  FORMAAAL != "I alt"
)

# Find gruppen med det største beløb til figurens overskrift.
stoerste_forbrugsgruppe <- slice_max(
  forbrug_seneste_aar,
  forbrug_mio_kr,
  n = 1,
  with_ties = FALSE
)

stoerste_forbrugsgruppe

# Divider med 1.000, så aksen viser mia. kr. i løbende priser.
ggplot(
  forbrug_seneste_aar,
  aes(x = reorder(FORMAAAL, forbrug_mio_kr), y = forbrug_mio_kr / 1000)
) +
  geom_col(fill = "#C5DDB3") +
  coord_flip() +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",")) +
  labs(
    title = paste0(
      "Største forbrugsgruppe i ", format(seneste_aarsdato, "%Y"),
      " · ", stoerste_forbrugsgruppe$FORMAAAL
    ),
    subtitle = "Husholdningernes forbrug på dansk område i løbende priser",
    x = NULL,
    y = "Mia. kr.",
    caption = "Kilde: Danmarks Statistik, tabel NAHC021."
  ) +
  theme_minimal()

forbrug_seneste_aar %>%
  filter(FORMAAAL == "Boligbenyttelse") %>%
  transmute(FORMAAAL, procent = round(andel * 100, 2))

# Samme plot som procent -------------------------------------------------------.

# Beregn hver gruppes andel af det samlede forbrug.
forbrug_seneste_aar$andel <- forbrug_seneste_aar$forbrug_mio_kr /
  forbrug_i_alt

ggplot(
  forbrug_seneste_aar,
  aes(x = reorder(FORMAAAL, andel), y = andel)
) +
  geom_col(fill = "#C5DDB3") +
  coord_flip() +
  scale_y_continuous(labels = label_percent(accuracy = 1)) +
  labs(
    title = paste0(
      "Største forbrugsgruppe i ", format(seneste_aarsdato, "%Y"),
      " · ", stoerste_forbrugsgruppe$FORMAAAL
    ),
    subtitle = "Husholdningernes forbrug på dansk område i løbende priser",
    x = NULL,
    y = "Andel af samlet forbrug (%)",
    caption = "Kilde: Danmarks Statistik, tabel NAHC021."
  ) +
  theme_minimal()


# Sammenlign seneste kvartal med samme kvartal tre år før ----------------------.

slutkvartal <- max(forbrug_kvartal$TID[!is.na(forbrug_kvartal$forbrug_mio_kr)])
startkvartal <- as.Date(sprintf(
  "%d-%s",
  as.integer(format(slutkvartal, "%Y")) - 3,
  format(slutkvartal, "%m-%d")
))

forbrug_start <- forbrug_kvartal %>%
  filter(TID == startkvartal, FORMAAAL != "I alt") %>%
  select(FORMAAAL, forbrug_start = forbrug_mio_kr)

forbrug_slut <- forbrug_kvartal %>%
  filter(TID == slutkvartal, FORMAAAL != "I alt") %>%
  select(FORMAAAL, forbrug_slut = forbrug_mio_kr)

# Match på gruppens navn, så samme forbrugsgruppe sammenlignes over tid.
forbrugsaendring <- inner_join(forbrug_start, forbrug_slut, by = "FORMAAAL")

# Beregn den procentvise ændring i de kædede forbrugstal.
forbrugsaendring$Diff_procent <- (
  forbrugsaendring$forbrug_slut / forbrugsaendring$forbrug_start - 1
) * 100

stoerste_stigning <- slice_max(
  forbrugsaendring, Diff_procent, n = 1, with_ties = FALSE
)

stoerste_stigning

ggplot(forbrugsaendring, aes(x = reorder(FORMAAAL, Diff_procent), y = Diff_procent)) +
  geom_col(fill = "#C5DDB3") +
  coord_flip() +
  labs(
    title = paste("Største stigning i forbruget ·", stoerste_stigning$FORMAAAL),
    subtitle = paste0(
      kvartalsnavn(startkvartal), "–", kvartalsnavn(slutkvartal),
      " · kædede 2020-priser"
    ),
    x = NULL,
    y = "Ændring i forbrug (%)",
    caption = "Kilde: Danmarks Statistik, tabel NKHC021."
  ) +
  theme_minimal()


# Opgave 4.4 Regressioner for de 15 forbrugsgrupper ============================

# Beregn DI's indikator som gennemsnittet af de fire spørgsmål -----------------.

forbrugertillid_fra_2000$DI_FTI <- (
  forbrugertillid_fra_2000$familie_nu +
    forbrugertillid_fra_2000$danmark_nu +
    forbrugertillid_fra_2000$koeb_nu +
    forbrugertillid_fra_2000$koeb_naeste_12_maaneder
) / 4

# Giv hver forbrugsgruppe sin egen kolonne, og koble på kvartal ----------------.

forbrug_kvartal_bred <- forbrug_kvartal %>%
  filter(TID >= as.Date("2000-01-01"), FORMAAAL != "I alt") %>%
  pivot_wider(names_from = FORMAAAL, values_from = forbrug_mio_kr)

regressionsdata <- inner_join(
  forbrug_kvartal_bred,
  select(forbrugertillid_fra_2000, TID, DI_FTI, DST_FTI),
  by = "TID"
)

# Vælg forbrugsgrupperne ved navn, så loopet ikke afhænger af kolonnerækkefølgen.
forbrugsgrupper <- setdiff(names(forbrug_kvartal_bred), "TID")

# Brug de samme observationer til begge modeller inden for hver gruppe.
# Y er forbruget i gruppen. X er enten DST-FTI eller DI-FTI.
resultater <- list()

for (gruppe in forbrugsgrupper) {
  modeldata <- data.frame(
    forbrug = regressionsdata[[gruppe]],
    DST_FTI = regressionsdata$DST_FTI,
    DI_FTI = regressionsdata$DI_FTI
  )
  modeldata <- modeldata[complete.cases(modeldata), ]
  
  DST_lm <- summary(lm(forbrug ~ DST_FTI, data = modeldata))
  DI_lm <- summary(lm(forbrug ~ DI_FTI, data = modeldata))
  
  resultater[[gruppe]] <- list(DST_lm = DST_lm, DI_lm = DI_lm)
}

# Hent R² fra hvert modelresumé, og gør tabellen klar til plottet --------------.

r2_df <- data.frame(
  Gruppe = names(resultater),
  DST_r2 = sapply(resultater, function(x) x$DST_lm$r.squared),
  DI_r2 = sapply(resultater, function(x) x$DI_lm$r.squared),
  row.names = NULL
)

r2_long <- rbind(
  data.frame(Gruppe = r2_df$Gruppe, R2 = r2_df$DST_r2, Indikator = "DST-FTI"),
  data.frame(Gruppe = r2_df$Gruppe, R2 = r2_df$DI_r2, Indikator = "DI-FTI")
)

# Sortér grupperne efter DST-modellernes forklaringsgrad.
raekkefoelge <- r2_df$Gruppe[order(r2_df$DST_r2)]
r2_long$Gruppe <- factor(r2_long$Gruppe, levels = raekkefoelge)

# Vis R² i procent. label_percent() omregner fx 0,20 til 20 % på aksen.
ggplot(r2_long, aes(x = Gruppe, y = R2, fill = Indikator)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_y_continuous(labels = label_percent(accuracy = 1)) +
  scale_fill_manual(values = c("DST-FTI" = "#BDD3E8", "DI-FTI" = "#C5DDB3")) +
  labs(
    title = "Forklaringsgrad for DST-FTI og DI-FTI",
    subtitle = "Simple lineære regressioner for de 15 forbrugsgrupper",
    x = NULL,
    y = "Forklaringsgrad (R²)",
    fill = NULL,
    caption = paste0(
      "Kilde: Danmarks Statistik, tabel NKHC021 og FORV1. ",
      kvartalsnavn(min(regressionsdata$TID)), "–",
      kvartalsnavn(max(regressionsdata$TID)), "."
    )
  ) +
  theme_bw()