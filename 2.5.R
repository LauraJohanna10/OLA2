# PAKKER =======================================================================

library(eurostat)
library(dplyr)
library(ggplot2)
library(tidyr)

# Opgave 5.1 Kvartalsvis årlig realvækst =======================================

# Hent husholdningernes forbrug for de ni lande --------------------------------

lande <- c("DK", "BE", "NL", "SE", "AT", "DE", "FR", "IT", "ES")

forbrug_euro_raw <- get_eurostat(
  "namq_10_fcs",         # Eurostats tabel med kvartalsvise forbrugstal, id
  filters = list(        # Vælg de dele af tabellen, vi skal bruge
    geo = lande,         # Landekoderne fra vektoren lande
    na_item = "P31_S14", # Husholdningernes forbrugsudgifter i alt
    unit = "CLV20_MEUR", # Kædede værdier i mio. euro med 2020 som referenceår
    s_adj = "SCA"        # Tallene er sæson- og kalenderkorrigerede
  ),
  time_format = "raw",  # Gem kvartalet som År og kvartal fx 2026Q3
  cache = FALSE          # Hent data på ny, og spring den lokale cache over
)

# Se kolonnenavnene og de første rækker.
names(forbrug_euro_raw)
head(forbrug_euro_raw)

# Rens data --------------------------------------------------------------------.

# Behold de tre kolonner, vi skal bruge, og giv dem tydelige navne.
forbrug_Q_euro <- select(
  forbrug_euro_raw,
  land = geo,
  kvartal = time,
  forbrug_mio_euro = values
)

# Gør kvartalskoderne til tekst, så de kan sammenlignes.
forbrug_Q_euro$kvartal <- as.character(forbrug_Q_euro$kvartal)

# Behold 1999, så vi kan beregne årlig vækst fra første kvartal 2000.
forbrug_Q_euro <- filter(forbrug_Q_euro, kvartal >= "1999-Q1")

# Sortér kvartalerne kronologisk inden for hvert land.
forbrug_Q_euro <- arrange(forbrug_Q_euro, land, kvartal)

head(forbrug_Q_euro)

# Beregn årlig realvækst -------------------------------------------------------.

# Tjek at alle lande har alle kvartaler
tjek <- table(forbrug_Q_euro$land, forbrug_Q_euro$kvartal)
all(tjek == 1)
dim(tjek) #9 lande og 111 kvartaler alt

# Sortér rækkerne, og gruppér efter land.
forbrug_Q_euro <- arrange(forbrug_Q_euro, land, kvartal)
forbrug_Q_euro <- group_by(forbrug_Q_euro, land)

# Tilføj årlig realvækst som en ny kolonne.
forbrug_Q_euro <- mutate(
  forbrug_Q_euro,
  aarlig_realvaekst = round((forbrug_mio_euro / lag(forbrug_mio_euro, 4) - 1) * 100, 2)
)

# Ophæv grupperingen efter beregningen.
forbrug_Q_euro <- ungroup(forbrug_Q_euro)

# Opgave 5.1 Vis realvæksten i de ni lande =====================================.

# Behold kvartaler fra 2000, hvor den årlige vækst kan beregnes.
vaekst_plot <- filter(forbrug_Q_euro, kvartal >= "2000-Q1")

# Vis første kvartal hvert femte år på x-aksen.
kvartaler_paa_aksen <- paste0(seq(2000, 2025, by = 5), "-Q1")

# Brug landenavne i figurerne frem for landekoder.
landenavne <- c(
  AT = "Østrig", BE = "Belgien", DE = "Tyskland",
  DK = "Danmark", ES = "Spanien", FR = "Frankrig",
  IT = "Italien", NL = "Holland", SE = "Sverige"
)

# Figur 1 – Ét panel pr. land med fælles akser ----------------------------------.

ggplot(vaekst_plot, aes(x = kvartal, y = aarlig_realvaekst, group = land)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_line(colour = "#8EB472", linewidth = 0.6) +
  facet_wrap(~ land, ncol = 3, scales = "fixed", labeller = as_labeller(landenavne)) +
  # Sæt en mærkning ved Q1 hvert fjerde år, og vis kun årstallet.
  scale_x_discrete(
    breaks = paste0(seq(2000, 2026, by = 3), "-Q1"),
    labels = function(kvartaler) substr(kvartaler, 1, 4)
  ) +
  labs(
    title = "Årlig realvækst i husholdningernes forbrug",
    x = "År",
    y = "Årlig realvækst (%)",
    caption = "Kilde: Egne beregninger på data fra Eurostat, namq_10_fcs."
  ) +
  theme_minimal() +
  theme(
    strip.background = element_rect(fill = "#DEEAF6", colour = NA),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Figur 2 – Fremhæv Spanien og Sverige -----------------------------------------.

ggplot(vaekst_plot, aes(x = kvartal, y = aarlig_realvaekst, group = land)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  
  # Tegn de syv øvrige lande først, så de ligger i baggrunden.
  geom_line(
    data = filter(vaekst_plot, !land %in% c("ES", "SE")),
    colour = "#D3D3D3",
    linewidth = 0.65
  ) +
  
  # Tegn Spanien og Sverige ovenpå.
  geom_line(
    data = filter(vaekst_plot, land %in% c("ES", "SE")),
    aes(colour = land),
    linewidth = 0.85,
    key_glyph = "point"
  ) +
  scale_colour_manual(
    values = c(ES = "#8EB472", SE = "#4F7FA8"),
    breaks = c("ES", "SE"),
    labels = c("Spanien", "Sverige")
  ) +
  
  # Vis de to lande som farvede firkanter i signaturen.
  guides(colour = guide_legend(override.aes = list(shape = 15, size = 4))) +
  
  # Sæt en mærkning ved Q1 hvert andet år, men vis kun årstallet.
  scale_x_discrete(
    breaks = paste0(seq(2000, 2026, by = 2), "-Q1"),
    labels = function(kvartaler) substr(kvartaler, 1, 4)
  ) +
  labs(
    title = "Forbrugsvæksten i Spanien svingede mest og Sverige var mest stabil",
    x = "År",
    y = "Årlig realvækst (%)",
    colour = NULL,
    caption = "Kilde: Egne beregninger på data fra Eurostat, namq_10_fcs."
  ) +
  theme_minimal() +
  theme(
    element_text(angle = 0),
    legend.position = "bottom"
  )

# Opgave 5.2 Gennemsnitlig årlig realvækst pr. land ============================.

# Tjek, om der mangler en vækstrate fra 2000 og frem.
anyNA(filter(forbrug_Q_euro, kvartal >= "2000-Q1")$aarlig_realvaekst)

# Behold kvartaler fra 2000, og gruppér rækkerne efter land.
vaekst_gennemsnit <- filter(forbrug_Q_euro, kvartal >= "2000-Q1")
vaekst_gennemsnit <- group_by(vaekst_gennemsnit, land)

# Beregn gennemsnittet af de årlige vækstrater for hvert land.
vaekst_gennemsnit <- summarise(
  vaekst_gennemsnit,
  gns_realvaekst = mean(aarlig_realvaekst),
  .groups = "drop"
)

# Vis landet med det højeste gennemsnit øverst.
vaekst_gennemsnit <- arrange(vaekst_gennemsnit, desc(gns_realvaekst))
vaekst_gennemsnit

# Plot er gns. pr. land --------------------------------------------------------.

# Tilføj landenavne, og find det land, der ligger øverst i tabellen.
vaekst_gennemsnit$landenavn <- unname(landenavne[vaekst_gennemsnit$land])
hoejeste_land <- vaekst_gennemsnit$landenavn[1]

# Find slutkvartalet i det datasæt, vi brugte til beregningen.
slutkvartal_52 <- max(forbrug_Q_euro$kvartal)

ggplot(
  vaekst_gennemsnit,
  aes(
    x = reorder(landenavn, gns_realvaekst),
    y = gns_realvaekst,
    fill = land == "SE"
  )
) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(
    values = c("TRUE" = "#BDD3E8", "FALSE" = "#E2EFD9"),
    guide = "none"
  ) +
  scale_y_continuous(labels = scales::label_number(decimal.mark = ",")) +
  labs(
    title = paste(hoejeste_land, "havde den højeste gennemsnitlige realvækst"),
    subtitle = paste0("Husholdningernes forbrug · 2000-Q1 til ", slutkvartal_52),
    x = NULL,
    y = "Gennemsnitlig årlig realvækst (%)",
    caption = "Kilde: Egne beregninger på data fra Eurostat, namq_10_fcs."
  ) +
  theme_minimal()

# Opgave 5.3 Realvækst med og uden coronaperioden ==============================

# Behold perioden fra 5.2, men udelad 2020-Q1 til og med 2021-Q4.
uden_corona <- filter(
  forbrug_Q_euro,
  kvartal >= "2000-Q1",
  kvartal < "2020-Q1" | kvartal > "2021-Q4"
)

# Beregn gennemsnittet uden coronaperioden for hvert land.
uden_corona <- group_by(uden_corona, land)
uden_corona <- summarise(
  uden_corona,
  gns_uden_corona = mean(aarlig_realvaekst),
  .groups = "drop"
)

# Sæt gennemsnittet uden corona sammen med gennemsnittet fra 5.2.
corona_sammenligning <- left_join(
  vaekst_gennemsnit,
  uden_corona,
  by = "land"
)

# Beregn, hvor meget gennemsnittet ændrer sig, når perioden udelades.
corona_sammenligning <- mutate(
  corona_sammenligning,
  forskel_procentpoint = gns_uden_corona - gns_realvaekst
)

# Vis landet med den største ændring øverst, uanset retning.
corona_sammenligning <- arrange(
  corona_sammenligning,
  desc(abs(forskel_procentpoint))
)

corona_sammenligning

# Plots – Vis realvæksten med og uden coronakvartaler ----------------------------.

# Vælg de to gennemsnit, der skal vises ved siden af hinanden.
corona_plotdata <- select(
  corona_sammenligning,
  landenavn,
  `Med alle kvartaler` = gns_realvaekst,
  `Uden coronakvartaler` = gns_uden_corona
)

# Lav én række pr. land og beregning, så ggplot kan vise to søjler pr. land.
corona_plotdata <- pivot_longer(
  corona_plotdata,
  cols = c(`Med alle kvartaler`, `Uden coronakvartaler`),
  names_to = "beregning",
  values_to = "gns_realvaekst"
)

# Find den højeste værdi på tværs af landene til den fælles y-akse.
maks_vaekst <- max(corona_plotdata$gns_realvaekst)

# Genbrug samme plotstil, og lad søjlebredden kunne ændres for hvert plot.
plot_corona <- function(data, titel, soejlebredde = 0.9) {
  ggplot(data, aes(x = landenavn, y = gns_realvaekst, fill = beregning)) +
    geom_col(
      width = soejlebredde,
      position = position_dodge(width = soejlebredde)
    ) +
    coord_cartesian(ylim = c(0, maks_vaekst)) +
    scale_fill_manual(
      values = c(
        "Med alle kvartaler" = "#BDD3E8",
        "Uden coronakvartaler" = "#8EB472"
      )
    ) +
    labs(
      title = titel,
      subtitle = "Udeladt periode: 2020-Q1 til 2021-Q4",
      x = "Land",
      y = "Gennemsnitlig årlig realvækst (%)",
      fill = NULL,
      caption = "Kilde: Egne beregninger på data fra Eurostat, namq_10_fcs."
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")
}

# Figur 1 – Sammenlign alle ni lande med standardbredden.
plot_corona(
  corona_plotdata,
  "Spanien får den største ændring, når coronakvartalerne udelades"
)

# Figur 2 – Vis Danmark og Spanien med smallere søjler.
plot_corona(
  filter(corona_plotdata, landenavn %in% c("Danmark", "Spanien")),
  "Uden coronakvartaler stiger gennemsnittet i Spanien og falder lidt i Danmark",
  soejlebredde = 0.25
)

# Opgave 5.4 Sammenlign gennemsnitlig realvækst før og fra 2020 =================.

# Brug samme analyseperiode som i 5.2.
vaekstfald <- filter(
  forbrug_Q_euro,
  kvartal >= "2000-Q1",
  kvartal <= slutkvartal_52
)

# Beregn begge gennemsnit pr. land.
vaekstfald <- group_by(vaekstfald, land)

vaekstfald <- summarise(
  vaekstfald,
  gns_foer = mean(aarlig_realvaekst[kvartal < "2020-Q1"]),
  gns_fra_2020 = mean(aarlig_realvaekst[kvartal >= "2020-Q1"]),
  .groups = "drop"
)

# Beregn faldet i procentpoint, og sæt det største fald øverst.
vaekstfald <- mutate(
  vaekstfald,
  Land = unname(landenavne[land]),
  fald_procentpoint = gns_foer - gns_fra_2020
)

vaekstfald <- arrange(vaekstfald, desc(fald_procentpoint))
vaekstfald <- select(vaekstfald, Land, gns_foer, gns_fra_2020, fald_procentpoint)

vaekstfald

# Vis faldet i den gennemsnitlige realvækst ------------------------------------.

ggplot(
  vaekstfald,
  aes(
    x = reorder(Land, fald_procentpoint),
    y = fald_procentpoint,
    fill = Land == "Sverige"
  )
) +
  # Nul skiller lande med lavere og højere gennemsnitlig vækst fra 2020.
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.4) +
  geom_col(width = 0.65) +
  coord_flip() +
  scale_fill_manual(
    values = c("TRUE" = "#BDD3E8", "FALSE" = "#E2EFD9"),
    guide = "none"
  ) +
  scale_y_continuous(labels = scales::label_number(decimal.mark = ",")) +
  labs(
    title = "Sverige havde det største fald i den gennemsnitlige realvækst",
    subtitle = paste0(
      "2000Q1–2019Q4 sammenlignet med 2020Q1–2026Q3"
    ),
    x = NULL,
    y = "Fald i gennemsnitlig årlig realvækst (procentpoint)",
    caption = "Kilde: Egne beregninger på data fra Eurostat, namq_10_fcs."
  ) +
  theme_minimal()
