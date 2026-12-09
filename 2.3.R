# Opgave 3.1 - Beregn modellernes estimerede værdier ===========================

# DI-FTI

# Hent de estimerede koefficienter fra DI-modellen
beta0_di <- coef(model_di_fti)[1]   # Intercept
beta1_di <- coef(model_di_fti)[2]   # Koefficient for DI_FTI

# Beregn hvilken realvækst modellen ville have forventet
# ud fra FTI-værdien i hvert kvartal
merged_di_fti_realvækst <- merged_di_fti_realvækst %>%
  mutate(
    fitted_manuelt = beta0_di + beta1_di * DI_FTI
  )


# DST-FTI

# Hent de estimerede koefficienter fra DST-modellen
beta0_dst <- coef(model_dst_fti)[1]   # Intercept
beta1_dst <- coef(model_dst_fti)[2]   # Koefficient for DST_FTI

# Beregn hvilken realvækst modellen ville have forventet
# ud fra FTI-værdien i hvert kvartal
merged_DST_fti_realvækst <- merged_DST_fti_realvækst %>%
  mutate(
    fitted_manuelt = beta0_dst + beta1_dst * DST_FTI
  )

#vi samler koeficienter i et dataframe for rapportens skyld
koefficienter <- data.frame(
  Beta0 = round(c(beta0_di, beta0_dst), 2),
  Beta1 = round(c(beta1_di, beta1_dst), 2)
)

koefficienter

#kan også løses med fitted()
#estimerede_værdier_di <- fitted(model_di_fti)
#estimerede_værdier_dst <- fitted(model_dst_fti)

# Opgave 3.2 - Beregn residualer ===============================================

#Manuel kode:
# DI-FTI
merged_di_fti_realvækst <- merged_di_fti_realvækst %>%
  mutate(
    residual = Aarlig_realvækst - fitted_manuelt
  )

# DST-FTI
merged_DST_fti_realvækst <- merged_DST_fti_realvækst %>%
  mutate(
    residual = Aarlig_realvækst - fitted_manuelt
  )

#kan også løses med residuls()
#residualer_di <- residuals(model_di_fti)
#residualer_dst <- residuals(model_dst_fti)

# Plot residualer for DI-FTI
ggplot(merged_di_fti_realvækst,
       aes(x = fitted_manuelt, y = residual)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Residualer vs. estimerede værdier - DI-FTI",
    x = "Estimeret årlig realvækst",
    y = "Residual"
  ) +
  theme_minimal()


# Plot residualer for DST-FTI
ggplot(merged_DST_fti_realvækst,
       aes(x = fitted_manuelt, y = residual)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Residualer vs. estimerede værdier - DST-FTI",
    x = "Estimeret årlig realvækst",
    y = "Residual"
  ) +
  theme_minimal()

# Plot residualer over tid - DI-FTI og DST-FTI ---------------------------------.

ggplot() +
  # Residualer for DI-FTI
  geom_point(
    data = merged_di_fti_realvækst,
    aes(x = kvartal, y = residual, group = 1, color = "DI-FTI"),
    position = "dodge"
  ) +
  
  # Residualer for DST-FTI
  geom_point(
    data = merged_DST_fti_realvækst,
    aes(x = kvartal, y = residual, group = 1, color = "DST-FTI"),
    position = "dodge"
  ) +
  
  # Vandret linje ved residual = 0
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  
  labs(
    title = "Modellens præcision varierer over tid",
    subtitle = "I nogle perioder ligger estimaterne tæt på den faktiske realvækst, mens den \ni andre perioder afviger markant mere.",
    x = "Kvartal",
    y = "Residualer",
    color = "Model",
    caption = "Kilde: Egen tilvirkning efter data fra DST"
  ) +
  
  theme_minimal() +
  
  # Vis kun nogle af kvartalerne på x-aksen
  scale_x_discrete(
    breaks = merged_di_fti_realvækst$kvartal[
      seq(1, nrow(merged_di_fti_realvækst), by = 4)
    ]
  ) +
  
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )


# Noter til at forstå plottet
# Den stiplede linje ved 0 er referencen:
# Punkt over 0 → den faktiske realvækst var højere end modellen estimerede → modellen underestimerede.
# Punkt under 0 → den faktiske realvækst var lavere end modellen estimerede → modellen overestimerede.
# Jo længere et punkt er fra 0, desto større fejl lavede modellen for den observation.

# Konklusion
# Residualerne ligger både over og under 0 i begge modeller.
# Størrelsen på residualerne varierer dog over tid, og der er perioder,
# hvor modellerne rammer væsentligt længere fra den faktiske realvækst.
# Modellernes præcision er dermed ikke konstant over tid.


# Opgave 3.3 - Beregn RSS og TSS ===============================================.

# RSS for DI-FTI
RSS_di <- sum(merged_di_fti_realvækst$residual^2)

# RSS for DST-FTI
RSS_dst <- sum(merged_DST_fti_realvækst$residual^2)

# TSS - den samlede variation i den årlige realvækst
TSS <- sum(
  (merged_di_fti_realvækst$Aarlig_realvækst -
     mean(merged_di_fti_realvækst$Aarlig_realvækst))^2
)

RSS_di
RSS_dst
TSS

# TSS på 793,35 er den samlede variation i den årlige realvækst.
# RSS_di på 488,27 er den del af variationen, som DI-modellen ikke kan forklare.
# RSS_dst på 577,72 er den del af variationen, som DST-modellen ikke kan forklare.
# Forskellen mellem TSS og RSS er dermed den variation, som modellen kan forklare.

# Opgave 3.4 - Beregn R² =======================================================.

R2_di <- 1 - (RSS_di / TSS)
R2_dst <- 1 - (RSS_dst / TSS)

R2_di
R2_dst

# DI-modellen har en forklaringsgrad (R²) på 0,385, hvilket betyder, at modellen forklarer ca. 38,5 % af variationen i den årlige realvækst.

# DST-modellen har en forklaringsgrad (R²) på 0,272 og forklarer dermed ca. 27,2 % af variationen i den årlige realvækst.

# DI-FTI forklarer altså en større del af variationen i realvæksten end DST-FTI i vores modeller.