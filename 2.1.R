# ============================================
# PAKKER
# ============================================
library(readxl)
library(dkstat)
library(dplyr)
library(ggplot2)
library(stringr)

# OPGAVE 1.1 =================================================================
# Find en tabel med byer og indbyggertal ved hjælp af dkstat

# RETRIEVING DATA --------------------------------------------------------------.
# Hent data fra Danmarks Statistik

# Vi bruger tabellen BY3 fra Danmarks Statistik.
# BY3 indeholder oplysninger om befolkningen i danske byområder
# og landdistrikter.

# Henter metadata for BY3
BY3meta <- dst_meta(
  table = "BY3",
  lang = "da",
  col_names = FALSE
)

BY3meta

# Vi undersøger hvilke variable, der findes i metadata.
names(BY3meta$values)

# Vi undersøger specifikt værdierne i variablen FOLKARTAET,
# så vi kan se, hvilken værdi der skal vælges for at hente folketal.
BY3meta$values$FOLKARTAET

# Vælg og hent de relevante observationer
# Filter til BY3 på dkstat.
BY3_filters <- list(
  BYER = "*",
  FOLKARTAET = "Folketal",
  Tid = "2026"
)

# Henter de valgte data fra Danmarks Statistik.
BY3_data <- dst_get_data(
  table = "BY3",
  query = BY3_filters,
  lang = "da"
)

View(BY3_data)

# Undersøger datasættets struktur og variabeltyper.
str(BY3_data)



# DATA PREPARATION - DATA CLEANING ---------------------------------------------.

# Opret et nyt dataframe med byoplysninger og folketal
BY3_byer <- select(BY3_data, BYER, value)

head(BY3_byer$BYER, 30)

# Gem de fem cifre i bykoden, før vi renser bynavnet.
BY3_byer <- mutate(BY3_byer, bykode = substr(BYER, 4, 8))

#Sletter tal i BYER
# sub() finder det angivne tekstmønster og erstatter det.
BY3_byer <- mutate(
  BY3_byer,
  BYER = sub("^[0-9]{8} [0-9]{3}-[0-9]{5} ", "", BYER)
)

# Omdøber kolonne navne
BY3_byer <- rename(BY3_byer, indbyggertal = value)
BY3_byer <- rename(BY3_byer, by = BYER)
View(BY3_byer)

# Fjerner "del af flere kommuner"
BY3_byer <- mutate(
  BY3_byer,
  BYER = sub(" \\(del af flere kommuner\\)$", "", BYER)
)

#Samler byer med samme bykode undtagen hovedstaden

# Del rækkerne i dem, der skal beholdes enkeltvis, og dem, der skal summeres.
hovedstad <- filter(BY3_byer, bykode == "01100")
andre_byer <- filter(BY3_byer, bykode != "01100")

# Gruppér de andre byer efter bykode, og beregn ét folketal pr. kode.
andre_byer <- group_by(andre_byer, bykode)
andre_byer <- summarise(
  andre_byer,
  by = first(by),
  indbyggertal = sum(indbyggertal),
  .groups = "drop"
)

# Saml resultatet i ét dataframe.
BY3_clean <- bind_rows(andre_byer, hovedstad)
View(BY3_clean)

# OPGAVE 1.2 ===================================================================
# Lav en kategorivariabel for bystørrelse

# DATA PREPARATION - DATA TRANSFORMATION ---------------------------------------.

# Vi har valgt fem bykategorier med udgangspunkt i
# Danmarks Statistiks intervaller for bystørrelse.
# DST's mere detaljerede intervaller samles til fem kategorier.

# Kategorier:
# landområder   = DST's landdistrikter
# landsby       = 200-499 indbyggere
# lille by      = 500-999 indbyggere
# almindelig by = 1.000-9.999 indbyggere
# større by     = 10.000-99.999 indbyggere
# storby        = 100.000+ indbyggere

# Kilde:
# https://www.dst.dk/Site/Dst/Udgivelser/nyt/GetAnalyse.aspx?cid=48868


# Vi opretter den nye variabel "bykategori" med case_when().

# "Uden fast bopæl" kan ikke kategoriseres
# direkte ud fra de almindelige intervaller for bystørrelse.


BY3_clean <- filter(BY3_clean, !(bykode %in% "99997"))

BY3_clean <- BY3_clean %>%
  mutate(bykategori = case_when(
    by == "Landdistrikter" ~ "landområder",
    indbyggertal >= 200 & indbyggertal <= 499 ~ "landsby",
    indbyggertal >= 500 & indbyggertal <= 999 ~ "lille by",
    indbyggertal >= 1000 & indbyggertal <= 9999 ~ "almindelig by",
    indbyggertal >= 10000 & indbyggertal <= 99999 ~ "større by",
    indbyggertal >= 100000 ~ "storby"
  ))

# Vi undersøger, om nogle observationer ikke har fået
# tildelt en bykategori.

filter(BY3_clean, is.na(bykategori))

# Kontrollen viser, at NA-værdier er byområder
# uden indbyggere.

# OPGAVE 1.3 ===================================================================
# Tilpas de to dataframes, så de kan merges via variablen by

# RETRIEVING DATA --------------------------------------------------------------.

# Vi indlæser boligdata fra Boligsiden.
# Nogle kolonner blev tidlgiere indlæst forkert, så vi tvinger dem ind som chr i første omgang
boligdata_raw <- read.csv(
  "boligsiden.csv",
  colClasses = c(
    kvmpris = "character",
    mdudg = "character",
    grund = "character"
  )
)

head(boligdata_raw)
nrow(boligdata_raw)
str(boligdata_raw)
length(unique(boligdata_raw$by))


# DATA PREPARATION - DATA CLEANING ---------------------------------------------.

boligdata <- boligdata_raw
View(boligdata)
boligdata <- boligdata[-1, ]

# Vi gør skrivemåden af bynavnene mere ensartet.
# str_to_sentence() sørger for at bynavnene starter
# med stort bogstav og ellers skrives med små bogstaver.
# Gør skrivemåden af bynavnene mere ensartet.
boligdata <- mutate(
  boligdata,
  by = str_to_sentence(by)
)

# Pris – fjern tusindtalsprikker og " kr.", og konvertér til tal.
boligdata <- mutate(
  boligdata,
  pris = as.numeric(gsub("[.]| kr[.]$", "", pris))
)
boligdata <- rename(boligdata, `pris kr.` = pris)

# Postnummer – gem som tekst.
boligdata <- mutate(
  boligdata,
  postnr = as.character(postnr)
)

# Liggetid – fjern "dag" eller "dage", og konvertér til tal.
boligdata <- mutate(
  boligdata,
  liggetid = as.numeric(sub(" +dage?$", "", liggetid))
)

boligdata <- rename(boligdata, `liggetid (dage)` = liggetid)

# Kvadratmeterpris – fjern tusindtalsprikken, og konvertér til tal.
boligdata <- mutate(
  boligdata,
  kvmpris = as.numeric(gsub(".", "", kvmpris, fixed = TRUE))
)
boligdata <- rename(boligdata, `kvm pris kr.` = kvmpris)

# Månedlig udgift – fjern tusindtalsprikken, og konvertér til tal.
boligdata <- mutate(
  boligdata,
  mdudg = as.numeric(gsub(".", "", mdudg, fixed = TRUE))
)
boligdata <- rename(boligdata, `månedlig udgift kr.` = mdudg)

# Grundstørrelse – fjern tusindtalsprikken, og konvertér til hele m².
boligdata <- mutate(
  boligdata,
  grund = as.integer(gsub(".", "", grund, fixed = TRUE))
)

# Kontrollér kolonnenavne og datatyper efter rensningen.
str(boligdata)

# Vi retter oe, ae og aa
boligdata <- boligdata %>%
  mutate(
    by = gsub("oe", "ø", by),
    by = gsub("ae", "æ", by),
    by = gsub("aa", "å", by),
    by = gsub("Oe", "Ø", by),
    by = gsub("Aa", "Å", by)
  )

# Vi retter oe, ae og aa for dst
BY3_clean <- BY3_clean %>%
  mutate(
    by = gsub("oe", "ø", by),
    by = gsub("ae", "æ", by),
    by = gsub("aa", "å", by),
    by = gsub("Oe", "Ø", by),
    by = gsub("Aa", "Å", by)
  )


# DATA EXPLORATION EFTER RENSNING ----------------------------------------------.

# Vi undersøger igen hvilke bynavne fra Boligsiden,
# der stadig ikke findes i BY3.
#
# Hvor mange observationer kan ikke matches på en forsvarlig måde.
rest <- data.frame(boligdata %>%
                     filter(!by %in% BY3_clean$by) %>%
                     count(by, sort = TRUE))
View(rest)

sum(rest$n) #618 kan ikke fordeles
# 1. Det er halve bynavne fx Øster..., kan løses hvis man finder en tabel med postnr
# 2. NA values. ny og bedre data retrivel, eller slet dem
# 3. Bydele DST ikke inddeler efter fx Brabrand -> Århus kan rettes med post nr tabel
# DST har ikke en postnur tabel der egner sig, man vil skulle finde den et 3. sted. 


# KONTROL FOR DUBLETTER I BY3 --------------------------------------------------.

# Vi undersøger om det samme bynavn findes flere gange i BY3.
#
# Det er vigtigt, fordi et merge kun på variablen "by"
# ellers kan koble en bolig til flere forskellige BY3-rækker.
filter(count(BY3_clean, by), n > 1)

# Da vi kun har bynavnet som fælles variabel mellem
# boligdata og BY3, kan vi ikke afgøre hvilken af to
# ens navngivne byer en bolig tilhører.

# Vi beholder derfor kun de bynavne, der forekommer
# én gang i BY3. Det mindsker risikoen for at koble
# boliger til den forkerte by.
BY3_clean <- filter(BY3_clean, n() == 1, .by = by)


# DATA PREPARATION - COMBINING DATA --------------------------------------------.

# Vi beholder kun de variable fra BY3,
# som vi skal bruge videre i analysen.
BY3_merge <- BY3_merge %>%
  select(by, indbyggertal, bykategori)

# Vælg de kolonner, der skal med i merget.
BY3_merge <- select(BY3_clean, by, indbyggertal, bykategori)

# Tilføj indbyggertal og bykategori til boligdata.
boligdata_merge <- left_join(boligdata, BY3_merge, by = "by")


# KONTROL AF DET ENDELIGE DATASET ----------------------------------------------.

# Vi undersøger det færdige datasæt.
head(boligdata_merge)

# Tjek, at merget har bevaret rækkeantallet.
nrow(boligdata_merge) == nrow(boligdata)

# Vi kontrollerer hvor der mangler indbyggertal
sum(is.na(boligdata_merge$indbyggertal))

boliger_uden_indbyggertal <- filter(
  boligdata_merge,
  is.na(indbyggertal)
)

View(boliger_uden_indbyggertal)
# Det er alle dem vi så der var fejl ved i bynavn, ovenfor, samt dem der er NA for bynavn. 


# OPGAVE 1.4 ===================================================================
# Kvadratmeterpris fordelt på bykategori

# Behold alle boliger med et indbyggertal fra BY3.
bydata_plot <- filter(boligdata_merge, !is.na(indbyggertal))

# Gem bykategori som faktor med den ønskede rækkefølge.
bydata_plot <- mutate(
  bydata_plot,
  bykategori = factor(
    bykategori,
    levels = c("landsby", "lille by", "almindelig by", "større by", "storby")
  )
)

# Behold boliger med både en af de fem kategorier og en kvm-pris.
bydata_plot <- filter(
  bydata_plot,
  !is.na(bykategori),
  !is.na(`kvm pris kr.`)
)

View(bydata_plot)

# SKal vi bruge gns eller median?
summary(bydata_plot$`kvm pris kr.`)

# Undersøger besynderligt høj max pris
hoje_kvmpriser <- filter(bydata_plot, `kvm pris kr.` > 50000)
hoje_kvmpriser <- arrange(hoje_kvmpriser, desc(`kvm pris kr.`))
hoje_kvmpriser <- mutate(
  hoje_kvmpriser,
  beregnet_kvmpris = round(`pris kr.` / størrelse),
  forskel = `kvm pris kr.` - beregnet_kvmpris
)

View(hoje_kvmpriser)

# Tilføj en kolonne med vores beregnede kvadratmeterpris for hele datasættet, da der er mange uoverenstemmseler
bydata_plot <- mutate(
  bydata_plot,
  beregnet_kvmpris = if_else(
    størrelse > 0,          # Har boligen et areal større end 0 m²?
    round(`pris kr.` / størrelse), # Ja: divider udbudsprisen med boligarealet.
    NA_real_               # Nej: gem en manglende talværdi.
  )
)

# Vis min., kvartiler, median, gennemsnit og maks. for hver bykategori.
by(
  bydata_plot[, c("kvm pris kr.", "beregnet_kvmpris")],
  bydata_plot$bykategori,
  summary
)

# PLOTS gns --------------------------------------------------------------------.

# Beregn begge gennemsnit pr. bykategori.
# Brug kun boliger, hvor begge kvadratmeterpriser er tilgængelige.
plot_data <- summarise(
  filter(
    bydata_plot,
    !is.na(bykategori),
    !is.na(`kvm pris kr.`),
    !is.na(beregnet_kvmpris)
  ),
  antal_boliger = n(),
  gns_oplyst = mean(`kvm pris kr.`),
  gns_beregnet = mean(beregnet_kvmpris),
  .by = bykategori
)

# Find den højeste søjle på tværs af de to plots.
# Begge plots får plads til denne værdi på y-aksen.
maks_y <- max(plot_data$gns_oplyst, plot_data$gns_beregnet)


# Plot 1 – gennemsnit af de oplyste kvadratmeterpriser fra CSV'en.
ggplot(plot_data, aes(x = bykategori, y = gns_oplyst)) +
  geom_col(fill = "steelblue") +
  expand_limits(y = maks_y) +
  labs(
    title = "Oplyst kvadratmeterpris pr. bykategori",
    x = "Bykategori",
    y = "Gennemsnitlig pris (kr./m²)"
  ) +
  theme_minimal()


# Plot 2 – gennemsnit af vores beregnede kvadratmeterpriser.
ggplot(plot_data, aes(x = bykategori, y = gns_beregnet)) +
  geom_col(fill = "steelblue") +
  expand_limits(y = maks_y) +
  labs(
    title = "Beregnet kvadratmeterpris pr. bykategori",
    subtitle = "Udbudspris divideret med boligareal for hver bolig",
    x = "Bykategori",
    y = "Gennemsnitlig pris (kr./m²)"
  ) +
  theme_minimal()

# PLOTS median -----------------------------------------------------------------.
# Beregn medianen for begge kvadratmeterpriser i hver bykategori.
# Brug kun boliger, hvor begge priser er tilgængelige.
plot_data_median <- summarise(
  filter(
    bydata_plot,
    !is.na(bykategori),
    !is.na(`kvm pris kr.`),
    !is.na(beregnet_kvmpris)
  ),
  median_oplyst = median(`kvm pris kr.`),
  median_beregnet = median(beregnet_kvmpris),
  .by = bykategori
)

# Find den højeste median, så de to plots får samme y-akse.
maks_y_median <- max(
  plot_data_median$median_oplyst,
  plot_data_median$median_beregnet
)

# Plot 1 – median af de oplyste kvadratmeterpriser fra CSV'en.
ggplot(plot_data_median, aes(x = bykategori, y = median_oplyst)) +
  geom_col(fill = "steelblue") +
  expand_limits(y = maks_y_median) +
  labs(
    title = "Median af oplyste kvadratmeterpriser",
    x = "Bykategori",
    y = "Medianpris (kr./m²)"
  ) +
  theme_minimal()

# Plot 2 – median af de kvadratmeterpriser, vi selv har beregnet.
ggplot(plot_data_median, aes(x = bykategori, y = median_beregnet)) +
  geom_col(fill = "steelblue") +
  expand_limits(y = maks_y_median) +
  labs(
    title = "Median af beregnede kvadratmeterpriser",
    subtitle = "Udbudspris divideret med boligareal for hver bolig",
    x = "Bykategori",
    y = "Medianpris (kr./m²)"
  ) +
  theme_minimal()