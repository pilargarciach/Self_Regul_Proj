library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(ggridges)

load("~/Self_Regulated_Proj/results2.RData")

names(datos1)[names(datos1) == "RegulacionExterna"] <- "ExternalRegulation"
names(datos1)[names(datos1) == "RegulacionIntroyectada"] <- "IntrojectedRegulation"
names(datos1)[names(datos1) == "RegulacionIdentificada"] <- "IdentifiedRegulation"
names(datos1)[names(datos1) == "RegulacionIntrinseca"] <- "IntrinsicRegulation"

nuevatabla <- datos1 %>%
  
  pivot_longer(cols = c(`ExternalRegulation`, `IntrojectedRegulation`,`IdentifiedRegulation`, `IntrinsicRegulation` ), names_to = "SR_Dim", values_to = "value")


ggplot(nuevatabla, aes(x = value, y = SR_Dim, fill = SR_Dim)) +
  
  geom_density_ridges() +
  
  theme_ridges() + 
  
  theme(legend.position = "none")


library(dplyr)
library(tidyr)

# Calcula las estadísticas de resumen para cada dimensión de regulación
estadisticas <- nuevatabla %>%
  group_by(SR_Dim) %>%
  summarise(
    Media = mean(value),
    Mediana = median(value),
    Desv_Estandar = sd(value),
    Min = min(value),
    Max = max(value)
  )

# Muestra la tabla de estadísticas
print(estadisticas)


