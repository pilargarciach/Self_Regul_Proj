library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)


load("~/Self_Regulated_Proj/results1.RData")


# Agrupar los datos por grupo y calcular la media de PreTest y PostTest para cada grupo
agrupados_por_grupo <- aggregate(cbind(Pre, Post) ~ Group, data = datos1, FUN = mean)

# Ver los datos agrupados
head(agrupados_por_grupo)

# Inicializar una lista para almacenar los resultados de las pruebas t
resultados_t_test <- list()

# Iterar sobre cada grupo
for(group in unique(datos1$Group)) {
  # Filtrar los datos para el grupo actual
  filtrado <- datos1[datos1$Group == group, ]
  
  # Realizar la prueba t de muestras emparejadas
  resultado <- t.test(filtrado$Pre, filtrado$Post, paired = TRUE)
  
  # Almacenar el resultado en la lista
  resultados_t_test[[paste0("1", group)]] <- resultado
  
  # Imprimir el resultado para el grupo actual
  print(paste0("Resultado para el grupo ", group, ":"))
  print(resultado)
}

# Ver todos los resultados juntos
lapply(resultados_t_test, function(x) print(x))


# Convertir la lista de resultados en un data frame
df_resultados_t_test <- do.call(rbind, lapply(resultados_t_test, function(x) {
  # Crear un data frame temporal con los resultados de la prueba t
  temp_df <- data.frame(
    Group = x$group, # Asume que 'group' es parte de los metadatos de cada prueba t
    t_value = x$t.value,
    df = x$parameter,
    p_value = x$p.value,
    estimate = x$estimate,
    conf.level = x$conf.int[1] # Asume que 'conf.int' es una lista con el intervalo de confianza
  )
  
  return(temp_df)
}))

# Ver el data frame resultante
head(df_resultados_t_test)

###ANÁLISIS INTRA E INTERSUJETOS

# Análisis Intra Sujetos (Paired t-test)
t.test(filtrado$Pre, filtrado$Post, paired = TRUE)

# Prueba Inter Sujetos (Independent samples t-test)
# Suponiendo que tienes dos grupos definidos por una variable 'grupo'
t.test(filtrado$Pre ~ filtrado$grupo)


##Función para crear tabla de análisis intra sujetos
crear_tabla_intra <- function(df, grupo) {
  # Filtrar el dataframe por el grupo especificado
  filtrado_grupo <- df[df$grupo == grupo, ]
  
  # Realizar la prueba T de muestras pareadas
  resultado <- t.test(filtrado_grupo$Pre, filtrado_grupo$Post, paired = TRUE)
  
  # Crear un data frame con los resultados
  tabla_resultado <- data.frame(
    Grupo = grupo,
    Valor_t = resultado$t.value,
    Grados_de_Libertad = resultado$parameter,
    Valor_p = resultado$p.value,
    Intervalo_Confianza_95 = paste(resultado$conf.int[1], resultado$conf.int[2], sep = ", "),
    Diferencia_Media_Estimada = round(resultado$estimate, 4),
    Sig = ifelse(resultado$p.value < 0.05, "Sí", "No")
  )
  
  return(tabla_resultado)
}

# Función para crear tabla de análisis inter sujetos
crear_tabla_inter <- function(df) {
  # Realizar la prueba T de muestras independientes
  resultado <- t.test(df$Pre ~ df$grupo)
  
  # Crear un data frame con los resultados
  tabla_resultado <- data.frame(
    Valor_t = resultado$t.value,
    Grados_de_Libertad = resultado$parameter,
    Valor_p = resultado$p.value,
    Intervalo_Confianza_95 = paste(resultado$conf.int[1], resultado$conf.int[2], sep = ", "),
    Diferencia_Media_Estimada = round(resultado$estimate, 4),
    Sig = ifelse(resultado$p.value < 0.05, "Sí", "No")
  )
  
  return(tabla_resultado)
}

# Suponiendo que 'filtrado' es tu dataframe original y tiene columnas 'Pre', 'Post', y 'grupo'

# Análisis Intra Sujetos por Grupo
tablas_intra <- lapply(1:4, function(grupo) {
  crear_tabla_intra(filtrado, grupo)
})

# Convertir lista a data frame para visualización fácil
tablas_intra_df <- do.call(rbind, tablas_intra)
print(tablas_intra_df)

# Análisis Inter Sujetos
tabla_inter <- crear_tabla_inter(filtrado)
print(tabla_inter)


