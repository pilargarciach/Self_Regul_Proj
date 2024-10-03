library(ggplot2)
library(ggforce)
library(dplyr)
library(tidyr)
library(readr)

load("~/Self_Regulated_Proj/ressult2.1.RData")


# Realizar el ANCOVA- MODELO 1
ancova_model <- aov(Post ~ Pre + ExternalRegulation + IntrojectedRegulation + IdentifiedRegulation + IntrinsicRegulation, data = datos1)

# Generar la tabla con los resultados del ANCOVA
ancova_table <- summary(ancova_model)

# Imprimir la tabla con los resultados del ANCOVA
print(ancova_table)


# Realizar el ANCOVA- MODELO 2
ancova_model2 <- aov(Post ~ Gender + Pre + Self_Regulation, data = datos)

# Generar la tabla con los resultados del ANCOVA
ancova_table2 <- summary(ancova_model2)

# Imprimir la tabla con los resultados del ANCOVA
print(ancova_table2)


library(knitr)

# Crear una tabla más estructurada
tabla_ancova <- kable(ancova_table2[[1]], 
                      caption = "Resultados del ANCOVA - Modelo 2",
                      format = "markdown",
                      digits = 3)

# Mostrar la tabla
print(tabla_ancova)

# Realizar el ANCOVA- MODELO 3
ancova_model3 <- aov(Post ~ Gender + Pre + Self_Regulation, data = datos)

# Generar la tabla con los resultados del ANCOVA
ancova_table3 <- summary(ancova_model3)

# Convertir el resultado del summary a un data frame
ancova_df <- as.data.frame(ancova_table3[[1]])

# Añadir una columna con los nombres de las filas
ancova_df <- cbind(Variable = rownames(ancova_df), ancova_df)

library(writexl)

# Exportar el data frame a Excel
write_xlsx(ancova_df, "resultados_ancova_modelo3.xlsx")



# Realizar el ANCOVA- MODELO 4
ancova_model4 <- aov(Post ~ Group + Pre + Self_Regulation, data = datos)

# Generar la tabla con los resultados del ANCOVA
ancova_table4 <- summary(ancova_model4)

# Imprimir la tabla con los resultados del ANCOVA
print(ancova_table4)
