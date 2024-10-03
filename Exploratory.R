library(dlookr)
library(tidyverse)
library(readxl)
library(ggplot2)
library(funModeling) 
library(tidyverse) 
library(Hmisc)
library(dplyr)
library(psych)

# Data charge

datos <- read_excel("C:/Users/Pily/Dropbox/Mi PC (DESKTOP-KD148NT)/Documents/Self_Regulated_Proj/data.xlsx")

##Estructura de los datos
str(datos)


##DESCRIPTIVOS
summary(datos$Group)
summary(datos$Gender)
summary(datos$Age)
summary(datos$Country)
summary(datos$Program)


##TABLAS

table(datos$Group)
table(datos$Gender)
table(datos$Age)
table(datos$Country)
table(datos$Program)

##GENRERAR UNA SOLA TABLA
tabla_Group <- table(datos$Group)
tabla_Gender <- table(datos$Gender)
tabla_Age <- table(datos$Age)
tabla_Country <- table(datos$Country)
tabla_Program <- table(datos$Program)

# Convertir a data frames para facilitar la combinación
df_Group <- data.frame(Group = names(tabla_Group), Count = as.vector(tabla_Group))
df_Gender <- data.frame(Gender = names(tabla_Gender), Count = as.vector(tabla_Gender))
df_Country <- data.frame(Country = names(tabla_Country), Count = as.vector(tabla_Country))
df_Age <- data.frame(Age = names(tabla_Age), Count = as.vector(tabla_Age))
df_Program <- data.frame(Program = names(tabla_Program), Count = as.vector(tabla_Program))

##Estandarizar los nombres de las columnas

df_Group <- data.frame(Category = df_Group$Group, Count = df_Group$Count, Variable = "Group")
df_Gender <- data.frame(Category = df_Gender$Gender, Count = df_Gender$Count, Variable = "Gender")
df_Age <- data.frame(Category = df_Age$Age, Count = df_Age$Count, Variable = "Age")
df_Country <- data.frame(Category = df_Country$Country, Count = df_Country$Count, Variable = "Country")
df_Age <- data.frame(Category = df_Age$Age, Count = df_Age$Count, Variable = "Age")
df_Program <- data.frame(Category = df_Program$Program, Count = df_Program$Count, Variable = "Program")

##generar una sola tabla

descrip <- rbind(
  df_Group,
  df_Gender,
  df_Country,
  df_Age,
  df_Program
)

# Renombramos las columnas para mayor claridad
names(descrip) <- c("Category", "Count", "Variable")

# Reordenamos las columnas si lo deseas
descrip <- descrip[, c("Variable", "Category", "Count")]

write.csv(descrip, "descriptivos.csv", row.names = FALSE)




##CREACIÓN DE LAS VARIABLES DE ITEMS AGURPADOS POR LAS DIMENSIONES DE AUTORREGULACIÓN


# Crear la variable Regulación externa
datos$RegulacionExterna <- rowSums(datos[, c("Q1", "Q6", "Q11", "Q13", "Q16")], na.rm = TRUE)

# Crear la variable Regulación introyectada
datos$RegulacionIntroyectada <- rowSums(datos[, c("Q2", "Q4", "Q8", "Q9", "Q14", "Q17")], na.rm = TRUE)

# Crear la variable Regulación identificada
datos$RegulacionIdentificada <- rowSums(datos[, c("Q3", "Q12", "Q15")], na.rm = TRUE)

# Crear la variable Regulación intrínseca
datos$RegulacionIntrinseca <- rowSums(datos[, c("Q5", "Q7", "Q10")], na.rm = TRUE)


# Crear la variable Self-Regulation Total

datos$Self_Regulation <- rowSums(datos[, c("RegulacionExterna", "RegulacionIntroyectada","RegulacionIdentificada", "RegulacionIntrinseca")], na.rm = TRUE)


# Tabla con dimensiones de Self-Regulation
datos1 <- datos[, c("ID","Group", "Pre","Post", "Program","Gender","Age","RegulacionExterna", "RegulacionIntroyectada", 
                         "RegulacionIdentificada", "RegulacionIntrinseca","Self_Regulation")]


## DESCRIPTIVOS

# Análisis descriptivo para una variable específica

summary(datos1$RegulacionExterna)
summary(datos1$RegulacionIntroyectada)
summary(datos1$RegulacionIdentificada)
summary(datos1$RegulacionIntrinseca)

summary(datos1$Pre)
summary(datos1$Post)

# Comparar entre grupos usando el método group_by y summarise- SELF-REGULATION
datos1 %>%
  group_by(Group) %>%
  summarise(media = mean(RegulacionExterna))

datos1 %>%
  group_by(Group) %>%
  summarise(media = mean(RegulacionIntroyectada))

datos1 %>%
  group_by(Group) %>%
  summarise(media = mean(RegulacionIdentificada))

datos1 %>%
  group_by(Group) %>%
  summarise(media = mean(RegulacionIntrinseca))

datos1 %>%
  group_by(Group) %>%
  summarise(media = mean(Self_Regulation))


# Comparar entre grupos usando el método group_by y summarise- PRE-POST

datos1 %>%
  group_by(Group) %>%
  summarise(media = mean(Pre))

datos1 %>%
  group_by(Group) %>%
  summarise(media = mean(Post))

##ANALISIS DE VARIANZA

# ANOVA

anova_test_pre <- aov(Pre ~ Group, data = datos1)
summary(anova_test_pre)

anova_test_post <- aov(Post ~ Group, data = datos1)
summary(anova_test_post)

anova_test_regexter <- aov(RegulacionExterna ~ Group, data = datos1)
summary(anova_test_regexter)

anova_test_regintro <- aov(RegulacionIntroyectada ~ Group, data = datos1)
summary(anova_test_regintro)

anova_test_regidentif <- aov(RegulacionIdentificada ~ Group, data = datos1)
summary(anova_test_regidentif)

anova_test_regintrins <- aov(RegulacionIntrinseca ~ Group, data = datos1)
summary(anova_test_regintrins)



library(dplyr)
library(ggplot2)

##VISUALIZACIÓN DE DATOS-anovas pre y post

# Calcular medias y intervalos de confianza para Pre y Post
media_pre <- aggregate(Pre ~ Group, data = datos1, FUN = mean)
intervalo_pre <- aggregate(Pre ~ Group, data = datos1, FUN = function(x) {
  c(mean(x) - qt(0.975, length(x)-1) * sd(x)/sqrt(length(x)), 
    mean(x) + qt(0.975, length(x)-1) * sd(x)/sqrt(length(x)))
})

media_post <- aggregate(Post ~ Group, data = datos1, FUN = mean)
intervalo_post <- aggregate(Post ~ Group, data = datos1, FUN = function(x) {
  c(mean(x) - qt(0.975, length(x)-1) * sd(x)/sqrt(length(x)), 
    mean(x) + qt(0.975, length(x)-1) * sd(x)/sqrt(length(x)))
})

# Fusionar resultados
resultados_pre <- merge(media_pre, intervalo_pre, by = "Group")
resultados_post <- merge(media_post, intervalo_post, by = "Group")

# Renombrar columnas para claridad
colnames(resultados_pre)[2] <- "Media_Pre"
colnames(resultados_pre)[3] <- "IC_Pre_Low"
colnames(resultados_pre)[4] <- "IC_Pre_High"

colnames(resultados_post)[2] <- "Media_Post"
colnames(resultados_post)[3] <- "IC_Post_Low"
colnames(resultados_post)[4] <- "IC_Post_High"


##graficos

# Cargar el paquete ggplot2
library(ggplot2)

# Crear el gráfico
ggplot(datos1, aes(x = Group, y = Pre, fill = Group)) +
  geom_bar(stat = "identity", position = position_dodge(), width = 0.7) +
  geom_errorbar(aes(ymin = IC_Pre_Low, ymax = IC_Pre_High), width = 0.2, position = position_dodge(0.9)) +
  geom_point(data = resultados_post, aes(x = Group, y = Media_Post, color = Group), shape = 19, size = 3) +
  geom_errorbar(data = resultados_post, aes(ymin = IC_Post_Low, ymax = IC_Post_High), width = 0.2, position = position_dodge(0.9)) +
  labs(title = "Comparación de Pre y Post Test", x = "Grupo", y = "Puntuación") +
  theme_minimal() +
  scale_fill_brewer(palette = "Set3") +
  scale_color_brewer(palette = "Set3")

##FIABILIDAD

library(psych)
library(MBESS)


variables <- datos1[, c("Pre", "Post", "Self_Regulation", "RegulacionExterna", "RegulacionIntroyectada", "RegulacionIdentificada", "RegulacionIntrinseca")]

fiabl_pre <- datos1[, "Pre", drop = FALSE]

# Calcular el alfa de Cronbach
alpha_pre <- alpha(fiabl_pre)
print(alpha_pre)
