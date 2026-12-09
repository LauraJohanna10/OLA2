# ============================================
# PAKKER
# ============================================
library(readxl)
library(dkstat)
library(car)
library(dplyr)
library(gt)
library(lubridate)
library(ggplot2)


# OPGAVE 2.1 - Opdatering af DI's forbrugertillidsindikator ====================

# 1. Hent data til DI-FTI ------------------------------------------------------.

# Se hvilke indikatorer der findes i FORV1
FORV1meta <- dst_meta(
  table = "FORV1",
  lang = "da",
  col_names = FALSE
)
FORV1meta$values$INDIKATOR$text

# Vælg de 4 spørgsmål som DI bruger til deres FTI
DI_filters <- list(
  INDIKATOR = c(
    "Familiens økonomiske situation i dag, sammenlignet med for et år siden",
    "Danmarks økonomiske situation i dag, sammenlignet med for et år siden",
    "Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket",
    "Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr."
  ),
  Tid = "*"
)

# Hent data fra Danmarks Statistik
DI_data <- dst_get_data(
  table = "FORV1",
  query = DI_filters,
  lang = "da"
)


# 2. Beregn DI-FTI pr. måned og kvartal ----------------------------------------.

di_fti_kvartal <- DI_data %>%
  
  # Beregn gennemsnittet af DI's 4 spørgsmål for hver måned
  group_by(TID) %>%
  summarise(
    DI_FTI_maaned = mean(value)
  ) %>%
  
  # Lav måned om til kvartal
  mutate(
    kvartal = paste0(year(TID), "Q", quarter(TID))
  ) %>%
  
  # Beregn gennemsnittet af de 3 måneder i hvert kvartal
  group_by(kvartal) %>%
  summarise(
    DI_FTI = mean(DI_FTI_maaned)
  )


# Se de seneste kvartaler
tail(di_fti_kvartal)

# 3. Hent husholdningernes forbrug ---------------------------------------------.

forbrug_filters <- list(
  TRANSAKT = "P.31 Husholdningernes forbrugsudgifter",
  PRISENHED = "2020-priser, kædede værdier, (mia. kr.)",
  SÆSON = "Sæsonkorrigeret",
  Tid = "*"
)

forbrug_data <- dst_get_data(
  table = "NKN1",
  query = forbrug_filters
)

# 4. Beregn årlig realvækst i forbruget ----------------------------------------.

husfb_kvartal <- forbrug_data %>%
  
  # Lav kvartal
  mutate(
    kvartal = paste0(year(TID), "Q", quarter(TID))
  ) %>%
  
  # Behold kun kvartal og forbrug
  select(
    kvartal,
    forbrug = value
  ) %>%
  
  # Beregn årlig realvækst
  # Vi sammenligner med samme kvartal året før = lag 4
  mutate(
    Aarlig_realvækst =
      (forbrug / lag(forbrug, 4) - 1) * 100
  )


# Se de seneste observationer
tail(husfb_kvartal)

# 5. Merge DI-FTI med realvæksten ----------------------------------------------. 

merged_di_fti_realvækst <- inner_join(
  husfb_kvartal,
  di_fti_kvartal,
  by = "kvartal"
)

DST_filters <- list(
  INDIKATOR = "Forbrugertillidsindikatoren",
  Tid = "*"
)

DST_data <- dst_get_data(
  table = "FORV1",
  query = DST_filters,
  lang = "da"
)

# 7. Beregn DST-FTI pr. kvartal ------------------------------------------------.

DST_fti_kvartal <- DST_data %>%
  
  # Lav måned om til kvartal
  mutate(
    kvartal = paste0(year(TID), "Q", quarter(TID))
  ) %>%
  
  # Beregn gennemsnittet af de 3 måneder i hvert kvartal
  group_by(kvartal) %>%
  summarise(
    DST_FTI = mean(value)
  )

# 8. Merge DST-FTI med realvæksten ---------------------------------------------.

merged_DST_fti_realvækst <- inner_join(
  husfb_kvartal,
  DST_fti_kvartal,
  by = "kvartal"
)

# 9. Afgræns perioden til 2000Q1 - 2026Q2 --------------------------------------.

# Q3 skal ikke med i regressionsmodellen,
# fordi vi endnu ikke har forbrugsdata for 2026Q3.

merged_di_fti_realvækst <- merged_di_fti_realvækst %>%
  filter(
    kvartal >= "2000Q1",
    kvartal <= "2026Q2"
  )

merged_DST_fti_realvækst <- merged_DST_fti_realvækst %>%
  filter(
    kvartal >= "2000Q1",
    kvartal <= "2026Q2"
  )

# Tjek perioden
range(merged_di_fti_realvækst$kvartal)

range(merged_DST_fti_realvækst$kvartal)

# 10. Beregn korrelation -------------------------------------------------------. 

korrelation_di_fti <- cor(
  merged_di_fti_realvækst$DI_FTI,
  merged_di_fti_realvækst$Aarlig_realvækst,
  use = "complete.obs"
)


korrelation_dst_fti <- cor(
  merged_DST_fti_realvækst$DST_FTI,
  merged_DST_fti_realvækst$Aarlig_realvækst,
  use = "complete.obs"
)

korrelation_di_fti
korrelation_dst_fti

# 11. Lav regressionsmodellerne ------------------------------------------------. 

# DI-FTI
model_di_fti <- lm(
  Aarlig_realvækst ~ DI_FTI,
  data = merged_di_fti_realvækst
)

# DST-FTI
model_dst_fti <- lm(
  Aarlig_realvækst ~ DST_FTI,
  data = merged_DST_fti_realvækst
)

# 12. Beregn forklaringsgrad R² ------------------------------------------------.

R2_di <- summary(model_di_fti)$r.squared

R2_dst <- summary(model_dst_fti)$r.squared

R2_di
R2_dst

# 13. Sammenlign DI-FTI og DST-FTI ---------------------------------------------.

sammenligning <- data.frame(
  Indikator = c(
    "DI-FTI",
    "DST-FTI"
  ),
  Korrelation = c(
    korrelation_di_fti,
    korrelation_dst_fti
  ),
  Forklaringsgrad = c(
    R2_di,
    R2_dst
  )
)

sammenligning

# Konklusion -------------------------------------------------------------------.

# DI-FTI har en korrelation med den årlige realvækst på ca. 0,620,
# mens DST-FTI har en korrelation på ca. 0,521.

# DI-modellen har en forklaringsgrad (R²) på ca. 0,385,
# mens DST-modellen har en forklaringsgrad på ca. 0,272.

# DI-FTI har dermed en stærkere lineær sammenhæng med den årlige
# realvækst i husholdningernes forbrug end DST-FTI i vores datasæt.

# Både korrelationen og forklaringsgraden er lavere end i DI's
# oprindelige analyse. Der skal dog tages højde for, at DI's analyse
# anvendte personligt forbrug, mens vi anvender husholdningernes
# forbrugsudgifter.

# Opgave 2.2 FORUDSIGELSE AF Q3 2026 ===========================================

# 1. Lav regressionsmodellen
# Y = årlig realvækst
# X = DI's forbrugertillidsindikator

# DI-FTI -----------------------------------------------------------------------.

# Hent DI-FTI-værdien for 2026Q3
DI_2026Q3 <- di_fti_kvartal %>%
  filter(kvartal == "2026Q3") %>%
  select(DI_FTI)

# Lav prediction af årlig realvækst
prediction_DI <- predict(
  model_di_fti,
  newdata = DI_2026Q3,
  interval = "prediction"
)

round(prediction_DI, digits = 2)


# DST-FTI ----------------------------------------------------------------------.

# Hent DST-FTI-værdien for 2026Q3
DST_2026Q3 <- DST_fti_kvartal %>%
  filter(kvartal == "2026Q3") %>%
  select(DST_FTI)

# Lav prediction af årlig realvækst
prediction_DST <- predict(
  model_dst_fti,
  newdata = DST_2026Q3,
  interval = "prediction"
)

round(prediction_DST, digits = 2)

# Fit: Modellens konkrete forudsigelse af den årlige realvækst.
# Lwr: Den nedre grænse for 95 % prediction-intervallet.
# Upr: Den øvre grænse for 95 % prediction-intervallet.

# Konklusion:
# DI-modellen forudsiger en årlig realvækst i husholdningernes forbrug på -0,28  %
# i 2026Q3, med et prediction-interval fra -4,61 % til 4,06 %.
#
# DST-modellen forudsiger en årlig realvækst på -0,80 %,
# med et prediction-interval fra -5,54 % til 3,95 %.
#
# Modellen forudsiger en svagt negativ årlig realvækst i 2026Q3.
# Det betyder, at husholdningernes reale forbrug forventes at være
# ca. 0,28 % lavere i 2026Q3 end i 2025Q3.
# Prediction-intervallerne er dog brede og indeholder både negativ og positiv vækst,
# hvilket viser, at der er stor usikkerhed forbundet med forudsigelserne.

# Opgave 2.3  Salg resten af året ==============================================

# Begge modeller forudsiger en svagt negativ årlig realvækst i 2026Q3,
# på henholdsvis -0,28 % for DI-FTI og -0,80 % for DST-FTI.
# Det kan umiddelbart give anledning til bekymring for salget.

# Forbruget har dog haft positiv årlig realvækst siden 2024Q2,
# hvilket den simple regressionsmodel ikke direkte tager højde for.
# Modellen baserer predictionen på sammenhængen mellem FTI og realvækst
# i hele perioden og bruger kun FTI som forklarende variabel.

# Samtidig er prediction-intervallerne brede og indeholder både negativ
# og positiv vækst. Vi vil derfor ikke konkludere sikkert, at forbruget
# vil falde, men predictionen kan ses som et tegn på en risiko for lavere
# forbrugsvækst.

#-0,28 % virker lidt overraskende efter en længere periode med positiv vækst, men: 
#predictionen fortæller, hvad FTI-modellen alene siger, 
#ikke nødvendigvis hvad den seneste udvikling i forbruget peger på. 
#til det ville vi skulle lave en multipel regression hvor tidligere forbrugsvækst også bruges som forklarende variabel.

