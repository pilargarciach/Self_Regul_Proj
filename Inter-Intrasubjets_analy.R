library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)


load("~/Self_Regulated_Proj/results1.RData")


datos2 <- datos1 %>%
  mutate(ID = row_number()) %>%
  pivot_longer(cols = c(Pre, Post),
               names_to = "Test",
               values_to = "Score")

head(datos2)

##PRUEBA INTRASUJETOS - T PAREADA- con todos los casos en general

t.test(Score ~ Test, paired = TRUE, data = datos2)

# Crear un dataframe con los resultados de la prueba T pareada
pareada <- data.frame(
  Paired_t_test = "Paired t-test",
  Data = "Score by Test",
  t_value = 3.2727,
  degrees_of_freedom = 88,
  p_value = 0.001523,
  alternative_hypothesis = "true mean difference is not equal to 0",
  ci_95_lower = 2.294867,
  ci_95_upper = 9.390527,
  sample_estimates_mean_difference = 5.842697
)

# Visualizar el dataframe creado
print(pareada)


##ANOVA ONE WAY para Analizar las diferenccias entre las medidas Pre y Post en cada Grupo.
library(dplyr)
library(dplyr)

# Suponiendo que datos1 es tu dataframe

# Calcular el promedio de Pre por Group
Prom_Pre <- aggregate(Pre ~ Group, datos1, mean)
colnames(Prom_Pre) <- c("Group", "Prom_Pre")

# Calcular el promedio de Post por Group
Prom_Post <- aggregate(Post ~ Group, datos1, mean)
colnames(Prom_Post) <- c("Group", "Prom_Post")

comp_group <- merge(Prom_Pre, Prom_Post, by = "Group")

##PRUEBA INTRASUJETOS -  T PAREADA- POR GRUPOS

datos3 <- Comp_group %>%
  mutate(Group = row_number()) %>%
  pivot_longer(cols = c(Prom_Pre, Prom_Post),
               names_to = "Prom_Test",
               values_to = "Prom_Score")

head(datos3)


t.test(Prom_Score ~ Prom_Test, paired = TRUE, data = datos3)

##T PAREADAS POR GRUPOS
library(car)
# Suponiendo que 'Group' es el factor que indica el grupo y 'Score' es la variable de interés
modelo_lm <- lm(Score ~ Group * Test, data = datos2)
anova_pareado <- Anova(modelo_lm, idata = datos2, idesign = ~ Group + Test + Group:Test, type = "III")
summary(anova_pareado, multivariate = F)

