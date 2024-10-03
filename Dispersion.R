library(ggplot2)
library(tidyverse)
library(ggpubr)
library(rstatix)
library(broom)
library(datarium)

##ANCOVAS PRE POST POR GRUPO
load("~/Self_Regulated_Proj/results1.RData")

##GENERANDO UNA NUEVA VARIABLE CON EL DELTA ENTRE EL PRE Y EL POST

# Generar la columna 'Delta' como la diferencia entre 'Pre' y 'Post'
datos1$Delta <- datos1$Post - datos1$Pre

##DIAGRAMA DE DISPERSIÓN ENTRE PRE TEST Y POSTEST

ggscatter(
  datos1, x = "Pre", y = "Post",
  color = "Group", add = "reg.line"
)+
  stat_regline_equation(
    aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = Group)
  )

library(dplyr)

# Crear una lista vacía para almacenar las bases de datos por grupo
bases_datos_por_grupo <- lapply(1:4, function(grupo) {
  # Filtrar los datos por el grupo actual
  datos_filtrados <- datos1 %>% filter(Group == grupo)
  
  # Guardar los datos filtrados en una nueva base de datos
  # Suponiendo que quieres guardarlas como archivos CSV
  write.csv(datos_filtrados, paste0("datos_grupo_", grupo, ".csv"), row.names = FALSE)
})

# Imprimir las rutas de las nuevas bases de datos creadas
lapply(bases_datos_por_grupo, function(x) print(x))

##DIAGRAMA DE DISPERSIÓN ENTRE PRE TEST Y POST TES POR GRUPO

##GRUPO 1

gr1 <- read_csv("C:/Users/Pily/Dropbox/Mi PC (DESKTOP-KD148NT)/Documents/Self_Regulated_Proj/datos_grupo_1.csv")
ggscatter(
  gr1, x = "Pre", y = "Post",
  color = "sr_level", add = "reg.line"
)+
  stat_regline_equation(
    aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = sr_level)
  )+
  labs(title = "Group 1") +
  theme_minimal() + # Aplica un tema minimalista
  theme(
    plot.title = element_text(size = 16), # Aumenta el tamaño del título del gráfico
    axis.title.x = element_text(size = 16), # Aumenta el tamaño de la etiqueta del eje x
    axis.title.y = element_text(size = 16), # Aumenta el tamaño de la etiqueta del eje y
    axis.text = element_text(size = 14), # Aumenta el tamaño del texto de las etiquetas de los puntos
    legend.text = element_text(size = 14), # Aumenta el tamaño del texto de las entradas de la leyenda
    legend.title = element_text(size = 16) # Aumenta el tamaño del título de la leyenda
  )

##GRUPO 2

gr2 <- read_csv("C:/Users/Pily/Dropbox/Mi PC (DESKTOP-KD148NT)/Documents/Self_Regulated_Proj/datos_grupo_2.csv")
ggscatter(
  gr2, x = "Pre", y = "Post",
  color = "sr_level", add = "reg.line"
)+
  stat_regline_equation(
    aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = sr_level)
  )+
  labs(title = "Group 2") +
  theme_minimal() + # Aplica un tema minimalista
  theme(
    plot.title = element_text(size = 16), # Aumenta el tamaño del título del gráfico
    axis.title.x = element_text(size = 16), # Aumenta el tamaño de la etiqueta del eje x
    axis.title.y = element_text(size = 16), # Aumenta el tamaño de la etiqueta del eje y
    axis.text = element_text(size = 14), # Aumenta el tamaño del texto de las etiquetas de los puntos
    legend.text = element_text(size = 14), # Aumenta el tamaño del texto de las entradas de la leyenda
    legend.title = element_text(size = 16) # Aumenta el tamaño del título de la leyenda
  )


##GRUPO 3

gr3 <- read_csv("C:/Users/Pily/Dropbox/Mi PC (DESKTOP-KD148NT)/Documents/Self_Regulated_Proj/datos_grupo_3.csv")
ggscatter(
  gr3, x = "Pre", y = "Post",
  color = "sr_level", add = "reg.line"
)+
  stat_regline_equation(
    aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = sr_level)
  )+
  labs(title = "Group 3") +
  theme_minimal() + # Aplica un tema minimalista
  theme(
    plot.title = element_text(size = 16), # Aumenta el tamaño del título del gráfico
    axis.title.x = element_text(size = 16), # Aumenta el tamaño de la etiqueta del eje x
    axis.title.y = element_text(size = 16), # Aumenta el tamaño de la etiqueta del eje y
    axis.text = element_text(size = 14), # Aumenta el tamaño del texto de las etiquetas de los puntos
    legend.text = element_text(size = 14), # Aumenta el tamaño del texto de las entradas de la leyenda
    legend.title = element_text(size = 16) # Aumenta el tamaño del título de la leyenda
  )

##GRUPO 4

gr4 <- read_csv("C:/Users/Pily/Dropbox/Mi PC (DESKTOP-KD148NT)/Documents/Self_Regulated_Proj/datos_grupo_4.csv")
ggscatter(
  gr4, x = "Pre", y = "Post",
  color = "sr_level", add = "reg.line"
)+
  stat_regline_equation(
    aes(label =  paste(..eq.label.., ..rr.label.., sep = "~~~~"), color = sr_level)
  )+
  labs(title = "Group 4") +
  theme_minimal() + # Aplica un tema minimalista
  theme(
    plot.title = element_text(size = 16), # Aumenta el tamaño del título del gráfico
    axis.title.x = element_text(size = 16), # Aumenta el tamaño de la etiqueta del eje x
    axis.title.y = element_text(size = 16), # Aumenta el tamaño de la etiqueta del eje y
    axis.text = element_text(size = 14), # Aumenta el tamaño del texto de las etiquetas de los puntos
    legend.text = element_text(size = 14), # Aumenta el tamaño del texto de las entradas de la leyenda
    legend.title = element_text(size = 16) # Aumenta el tamaño del título de la leyenda
  )

## TODOS LOS GRÁFICOS EN UNO SOLO

todos_grupos <- rbind(gr1, gr2, gr3, gr4)

ggplot(todos_grupos, aes(x = Pre, y = Post, color = sr_level)) +
  geom_point() + # Usa geom_point() para puntos
  geom_smooth(method = "lm", se = FALSE, aes(group = sr_level), linetype = "dashed") + # Usa geom_smooth() para la línea de regresión
  facet_wrap(~ Group, scales = "free_x", labeller = label_both) + # Divide el gráfico por grupo
  labs(title = "Dispersion plot Pre-test and Post-test by group", x = "Pre", y = "Post") + # Establece el título y las etiquetas de los ejes
  theme_light() + # Aplica un tema minimalista
  guides(color = guide_legend(title = "Self-Regulation level", title.size = 16))+ # Aplica un tema minimalista
  theme(
    plot.title = element_text(size = 16), # Aumenta el tamaño del título del gráfico
    axis.title.x = element_text(size = 16), # Aumenta el tamaño de la etiqueta del eje x
    axis.title.y = element_text(size = 16), # Aumenta el tamaño de la etiqueta del eje y
    axis.text = element_text(size = 14), # Aumenta el tamaño del texto de las etiquetas de los puntos
    legend.text = element_text(size = 14), # Aumenta el tamaño del texto de las entradas de la leyenda
    legend.title = element_text(size = 16) # Aumenta el tamaño del título de la leyenda
  ) # Mejora la legenda



