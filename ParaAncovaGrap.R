
load("~/Self_Regulated_Proj/results1.RData")

names(datos1)[names(datos1) == "Pre"] <- "1_Pre"

names(datos1)[names(datos1) == "Post"] <- "2_Post"

datos1$sr_level <- factor(datos1$sr_level, levels = c("Low", "High"), labels = c("Low_Self-Regulation", "High_Self-Regulation"))

library(tidyverse)

datosarreglados <- datos1 %>% pivot_longer(., cols = c(4,3), names_to = "Measurements", values_to = "Score")

##COMPARACIÓN POR NIVELES DE REGULACIÓN

library(ggstatsplot)
set.seed(123)


grouped_ggwithinstats(
  data            = datosarreglados,
  x               = Measurements,
  y               = Score,
  type            = "p",
  xlab            = "Measurements",
  ylab            = "Score",
  grouping.var    = sr_level
)




library(ggstatsplot)
set.seed(123)

grouped_ggwithinstats(
  data            = datosarreglados,
  x               = Measurements,
  y               = Score,
  type            = "p",
  xlab            = "Measurements",
  ylab            = "Score",
  grouping.var    = Group
)

library(ggstatsplot)
set.seed(123)

grouped_ggwithinstats(
  data            = datosarreglados,
  x               = Measurements,
  y               = Score,
  type            = "p",
  xlab            = "Measurements",
  ylab            = "Score",
  grouping.var    = GroupSize
)


