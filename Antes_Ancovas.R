library(dplyr)
library(car)

##AJUSTE DE VARIABLE DEPENDIENTE PARA ELIMINAR INFLUENCIA DE COVARIABLES


load("~/Self_Regulated_Proj/results1.RData")

# 1. Regresión lineal
modelo_pre <- lm(Pre ~ sr_level + GroupSize, data = datos1)
modelo_post <- lm(Post ~ sr_level + GroupSize, data = datos1)

# 2. Cálculo de residuos
datos1$residuos_pre <- residuals(modelo_pre)
datos1$residuos_post <- residuals(modelo_post)

# 3. Ajuste de medias
medias_ajustadas <- datos1 %>%
  group_by(Group) %>%
  summarise(
    media_ajustada_pre = mean(residuos_pre),
    media_ajustada_post = mean(residuos_post)
  )

# 4. Modelo estadístico (ANCOVA)
ancova_pre <- aov(Pre ~ Group + sr_level + GroupSize, data = datos1)
ancova_post <- aov(Post ~ Group + sr_level + GroupSize, data = datos1)

# 5. Estimación de parámetros y resumen del modelo
summary(ancova_pre)
summary(ancova_post)

# Visualización de las medias ajustadas
plot(medias_ajustadas$Group, medias_ajustadas$media_ajustada_pre, 
     main="Medias Ajustadas Pre", xlab="Grupo", ylab="Media Ajustada")
plot(medias_ajustadas$Group, medias_ajustadas$media_ajustada_post, 
     main="Medias Ajustadas Post", xlab="Grupo", ylab="Media Ajustada")

# Test de homogeneidad de pendientes (asunción del ANCOVA)
ancova_pre_interact <- aov(Pre ~ Group * sr_level + Group * GroupSize, data = datos1)
ancova_post_interact <- aov(Post ~ Group * sr_level + Group * GroupSize, data = datos1)

summary(ancova_pre_interact)
summary(ancova_post_interact)


## EXAMIANR LOS COHEFICIENTES

# Para el modelo pre-test
summary(ancova_pre)$coefficients

# Para el modelo post-test
summary(ancova_post)$coefficients

#MEDIDAS AJUSTADAS 
table(datos1$Group)

library(emmeans)

##EN EL PRE-TEST

# Medias ajustadas para el pre-test
medias_pre <- emmeans(ancova_pre, ~ Group)
print(medias_pre)

# Comparaciones por pares para el pre-test
comparaciones_pre <- pairs(medias_pre)
print(comparaciones_pre)

# Gráfico para el pre-test
library(ggplot2)

medias_pre_df <- as.data.frame(medias_pre)

ggplot(medias_pre_df, aes(x = Group, y = emmean)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.2) +
  theme_minimal() +
  labs(title = "Medias ajustadas por grupo (Pre-test)",
       y = "Media ajustada",
       x = "Grupo") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Comparaciones múltiples para el pre-test
library(multcomp)
mc_pre <- glht(ancova_pre, linfct = mcp(Group = "Tukey"))
summary(mc_pre)
plot(mc_pre)

