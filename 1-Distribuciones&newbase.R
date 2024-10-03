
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




##CREACIÓN DE LAS VARIABLES DE ITEMS AGRUPADOS POR LAS DIMENSIONES DE AUTORREGULACIÓN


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
                    "RegulacionIdentificada", "RegulacionIntrinseca", "Self_Regulation" )]

summary(datos1$Self_Regulation)

##CALCULO DE mediana PARA ESTABLECER RANGOS EN SELF-REGUL

mediana <- quantile(datos1$Self_Regulation, probs = c(0.5), na.rm = TRUE)
print(mediana)

#CREANDO LOS GRUPOS DE NIVELES DE SELF-REGUL

datos1$sr_level <- cut(datos1$Self_Regulation, 
                    breaks = c(-Inf, mediana, Inf),
                    labels = c("Low","High"),
                    include.lowest = TRUE)

table(datos1$sr_level)

##DETALLE DE LAS AGRUPACIONES POR NIVELES 

# Para el grupo Low
low_scores <- datos1$Self_Regulation[datos1$sr_level  == "Low"]
cat("Puntajes en el grupo Low:\n")
print(sort(low_scores))

# Para el grupo Middle
middle_scores <- datos1$Self_Regulation[datos1$sr_level  == "Middle"]
cat("\nPuntajes en el grupo Middle:\n")
print(sort(middle_scores))

# Para el grupo High
high_scores <- datos1$Self_Regulation[datos1$sr_level  == "High"]
cat("\nPuntajes en el grupo High:\n")
print(sort(high_scores))

##CREANDO VARIABLE DE # DE INTEGRANTES POR GRUPO

group_sizes <- as.data.frame(table(datos1$Group))
names(group_sizes) <- c("Group", "GroupSize")

# Ahora, añadimos esta información a nuestra base de datos original
datos1 <- merge(datos1, group_sizes, by = "Group", all.x = TRUE)

##DISTRIBUCIONES DEL PRE Y EL POST
library(ggplot2)
library(tidyr)

##PARA CAMBIAR EL ORDEN PORQUE EL GRAFICO SE ORGANIZA EN ORDEN ALFABETICO Y dispone primero el Post y luego el Pre

#names(datos1)[names(datos1) == "Pre"] <- "1Pre"

#names(datos1)[names(datos1) == "Post"] <- "2Post"

# Preparar los datos
datos_long <- tidyr::pivot_longer(datos1, 
                                  cols = c(Pre, Post),
                                  names_to = "Measure", 
                                  values_to = "Value")

# Crear el gráfico
ggplot(datos_long, aes(x = Value, fill = Measure)) +
  geom_density(alpha = 0.7) +
  labs(title = "Pre and Post density distribution",
       x = "Value",
       y = "Density") +
  scale_fill_manual(values = c("Pre" = "#EEE8CD", "Post" = "#00BFFF")) +
  theme_light() +
  theme(legend.position = "top", text = element_text(size = 14),  
        axis.title = element_text(size = 16),  
        axis.text = element_text(size = 14),  
        plot.title = element_text(size = 18, face = "bold"),  
        legend.title = element_text(size = 14),  
        legend.text = element_text(size = 12)  
  ) +
  geom_vline(data = datos_long %>% group_by(Measure) %>% summarise(mean_val = mean(Value)),
             aes(xintercept = mean_val, color = Measure),
             linetype = "dashed", size = 1) +
  scale_color_manual(values = c("Pre" = "darkblue", "Post" = "darkred"))

##ESTADISTICOS DE DISTRIBUCIONES

library(moments)

# Imprimir estadísticas descriptivas
cat("Estadísticas descriptivas de Pre:\n")
print(summary(datos1$Pre))
cat("\nDesviación estándar de Pre:", sd(datos1$Pre))

cat("\n\nEstadísticas descriptivas de Post:\n")
print(summary(datos1$Post))
cat("\nDesviación estándar de Post:", sd(datos1$Post))

# Imprimir algunas estadísticas descriptivas
cat("Estadísticas descriptivas de la variable Pre:\n")
print(summary(datos1$Pre))

# Calcular y mostrar la desviación estándar
cat("\nDesviación estándar:", sd(datos1$Pre))

# Prueba de normalidad (opcional)
shapiro_test <- shapiro.test(datos1$Pre)
cat("\n\nPrueba de Shapiro-Wilk para normalidad:\n")
print(shapiro_test)

# Prueba de normalidad (opcional)
shapiro_test <- shapiro.test(datos1$Post)
cat("\n\nPrueba de Shapiro-Wilk para normalidad:\n")
print(shapiro_test)

##ADICIONALES- PRE

# Cargar las librerías necesarias

library(moments)

# Para Pre
cat("\nEstadísticas para Pre:\n")
cat("Estadísticas descriptivas:\n")
print(summary(datos1$Pre))
cat("Desviación estándar:", sd(datos1$Pre), "\n")
cat("Asimetría:", skewness(datos1$Pre), "\n")
cat("Curtosis:", kurtosis(datos1$Pre), "\n")

# Identificar valores atípicos para Pre
outliers_pre <- boxplot.stats(datos1$Pre)$out
cat("Número de valores atípicos:", length(outliers_pre), "\n")
if(length(outliers_pre) > 0) {
  cat("Valores atípicos:", outliers_pre, "\n")
}

# Análisis de colas para Pre
if (kurtosis(datos1$Pre) > 3) {
  cat("Tipo de colas: Pesadas (leptocúrtica)\n")
} else if (kurtosis(datos1$Pre) < 3) {
  cat("Tipo de colas: Ligeras (platicúrtica)\n")
} else {
  cat("Tipo de colas: Normales (mesocúrtica)\n")
}

# Prueba de normalidad para Pre
shapiro_test_pre <- shapiro.test(datos1$Pre)
cat("Prueba de Shapiro-Wilk para normalidad:\n")
print(shapiro_test_pre)

# Para Post
cat("\nEstadísticas para Post:\n")
cat("Estadísticas descriptivas:\n")
print(summary(datos1$Post))
cat("Desviación estándar:", sd(datos1$Post), "\n")
cat("Asimetría:", skewness(datos1$Post), "\n")
cat("Curtosis:", kurtosis(datos1$Post), "\n")

# Identificar valores atípicos para Post
outliers_post <- boxplot.stats(datos1$Post)$out
cat("Número de valores atípicos:", length(outliers_post), "\n")
if(length(outliers_post) > 0) {
  cat("Valores atípicos:", outliers_post, "\n")
}

# Análisis de colas para Post
if (kurtosis(datos1$Post) > 3) {
  cat("Tipo de colas: Pesadas (leptocúrtica)\n")
} else if (kurtosis(datos1$Post) < 3) {
  cat("Tipo de colas: Ligeras (platicúrtica)\n")
} else {
  cat("Tipo de colas: Normales (mesocúrtica)\n")
}

# Prueba de normalidad para Post
shapiro_test_post <- shapiro.test(datos1$Post)
cat("Prueba de Shapiro-Wilk para normalidad:\n")
print(shapiro_test_post)

##T STUDENT DE PRUEBAS APAREADAS

tstud <- t.test(datos1$Pre, datos1$Post, paired = TRUE)

# Imprimir el resultado
print(tstud)

# Gráfico Q-Q para Pre
qqnorm(datos1$Pre)
qqline(datos1$Pre)

##CALCULAR MAGNITUD DEL EFECTO

# Diferencia de medias
diferencia_media <- -5.842697

# Magnitud del efecto (diferencia de medias absoluta)
magnitud_efecto <- abs(diferencia_media)

# Imprimir la magnitud del efecto
print(paste("Magnitud del efecto:", magnitud_efecto))

##EFECTO CON  Cohen's d

# Medias
media_Pre <- 70.67 
media_Post <- 76.52 

# Desviaciones estándar
desviacion_estandar_Pre <- 18.57
desviacion_estandar_Post <- 16.10

# Calcular la raíz cuadrada de la suma ponderada de las varianzas
raiz_cuadrada_suma_varianzas <- sqrt((desviacion_estandar_Pre^2 + desviacion_estandar_Post^2) / 2)

# Calcular Cohen's d
cohen_d <- (media_Pre - media_Post) / raiz_cuadrada_suma_varianzas

# Imprimir el resultado
print(paste("Tamaño del efecto (Cohen's d):", cohen_d))

