library(dplyr)
library(car)

##PRUEBAS DE HOMOGENEIDAD

##SHAPIRO WILK PARA VERIFICAR LA NORMALIDAD DE LOS DATOS

load("~/Self_Regulated_Proj/results1.RData")

# Prueba de Shapiro-Wilk para la columna 'pre'
shapiro_pre <- shapiro.test(datos1$Pre)
print(shapiro_pre$p.value)

# Prueba de Shapiro-Wilk para la columna 'post'
shapiro_post <- shapiro.test(datos1$Post)
print(shapiro_post$p.value)

##LEVEN PARA EVALUAR LAS VARIANZAS ENTRE LOS GRUPOS PRE Y POST

# Crear un factor para indicar los grupos (pre y post)
datos1$Group <- factor(rep(c("Pre", "Post"), each=nrow(datos1)/2))

# Verificar que el número total de elementos sea correcto
if(nrow(datos1) %% 2 != 0) {
  warning("El número de filas es impar, ajustando el último valor del grupo.")
  datos1$grupo[nrow(datos1)] <- "post" # Ajustar el último valor si es necesario
}

# Reestructurar los datos para la prueba de Levene
# Suponiendo que 'pre' y 'post' son medidas repetidas en el mismo sujeto
# Creamos un dataframe largo para la prueba
datos_largo <- reshape(datos1, direction="long", varying=list(c("pre", "post")), v.names="medida", times=c("pre", "post"), timevar="grupo")

# Realizar la prueba de Levene
levene_test <- leveneTest(medida ~ grupo, data = datos_largo)
print(levene_test$p.value)


##Cohen effect d POR NIVELES GRUPOS DE NIVEL DE REGULACIÓN ENTRE PRE TEST Y POSTTEST
##HIGH REGULATION
# Filtrar los datos para incluir solo estudiantes con High_Self-Regulation
datos_filtrados <- subset(datos1, sr_level == "High")
# Calcular las medias
media_Pre <- mean(datos_filtrados$Pre)
media_Post <- mean(datos_filtrados$Post)

# Calcular las desviaciones estándar
sd_Pre <- sd(datos_filtrados$Pre)
sd_Post <- sd(datos_filtrados$Post)

# Calcular la varianza combinada
n_Pre <- length(datos_filtrados$Pre)
n_Post <- length(datos_filtrados$Post)
var_combinada <- ((n_Pre - 1) * sd_Pre^2 + (n_Post - 1) * sd_Post^2) / (n_Pre + n_Post - 2)

# Calcular Cohen d
cohen_d <- (media_Post - media_Pre) / sqrt(var_combinada)

# Imprimir el resultado
print(paste("Cohen d para High_Self-Regulation:", cohen_d))

# Calcular la diferencia entre 'Post' y 'Pre' para cada caso
diferencia <- datos1$Post - datos1$Pre

diferencia_promedio <- mean(diferencia)

# Mostrar el puntaje de diferencia promedio en la consola
print(diferencia_promedio)


##LOW REGULATION

##Cohen effect d POR NIVELES GRUPOS DE NIVEL DE REGULACIÓN ENTRE PRE TEST Y POSTTEST

# Filtrar los datos para incluir solo estudiantes con High_Self-Regulation
datos_filtrados <- subset(datos1, sr_level == "Low")
# Calcular las medias
media_Pre <- mean(datos_filtrados$Pre)
media_Post <- mean(datos_filtrados$Post)

# Calcular las desviaciones estándar
sd_Pre <- sd(datos_filtrados$Pre)
sd_Post <- sd(datos_filtrados$Post)

# Calcular la varianza combinada
n_Pre <- length(datos_filtrados$Pre)
n_Post <- length(datos_filtrados$Post)
var_combinada <- ((n_Pre - 1) * sd_Pre^2 + (n_Post - 1) * sd_Post^2) / (n_Pre + n_Post - 2)

# Calcular Cohen d
cohen_d <- (media_Post - media_Pre) / sqrt(var_combinada)

# Imprimir el resultado
print(paste("Cohen d para Low_Self-Regulation:", cohen_d))

# Calcular la diferencia entre 'Post' y 'Pre' para cada caso
diferencia <- datos1$Post - datos1$Pre

diferencia_promedio <- mean(diferencia)

# Mostrar el puntaje de diferencia promedio en la consola
print(diferencia_promedio)
